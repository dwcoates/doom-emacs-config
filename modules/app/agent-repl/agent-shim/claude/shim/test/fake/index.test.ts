/**
 * The mocked vendor's ENGINE: identity, the turn loop, the block split, and
 * every `QueryLike` control verb.
 *
 * Scenario families have their own suites. This one pins the machinery every
 * scenario stands on, because a defect here is invisible in a scenario test
 * (which asserts what the scenario said, not how the engine said it).
 */
import { existsSync, mkdtempSync, readFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { afterEach, describe, expect, it, vi } from "vitest";
import { logRecordsSince } from "../log-records.js";
import { writeTranscript } from "../vendor-transcript.js";
import { join } from "node:path";

import {
  createFakeQuery,
  defaultSpoolRoot,
  fakeBridgeSessionId,
  FAIL_TURN_MARKER,
  FAKE_ACCOUNT_INFO,
  FAKE_AGENTS,
  FAKE_COMMANDS,
  FAKE_MCP_SERVERS,
  FAKE_MODELS,
  SPOOL_ROOT_ENV,
  TURN_GATE_PATH_ENV,
  TURN_GATE_TEXT_ENV,
  vendorTaskType,
  type FakeQuery,
} from "../../src/fake/index.js";
import type { CanUseToolLike, QueryLike, SdkMessage, SdkUserMessage } from "../../src/sdk/types.js";

import { transcriptPath } from "../../src/engine/vendor-paths.js";
import { RESUME_DROPS_TURN_REFUSAL_PREFIX } from "../../src/engine/rollback.js";
import {
  FAKE_DEFAULT_EFFORT,
} from "../../src/fake/catalogs.js";
import { HARNESS_NOW_MS, driveScenario, ofType, recordsOfType, theResult, type Driven } from "./harness.js";

/**
 * A drive's first `result` message, as the event a `during` waits on
 * (driveScenario's onMessage), never a poll of the messages delivered.
 */
function resultDelivered(): { onMessage: (message: SdkMessage) => void; delivered: Promise<void> } {
  let resolve!: () => void;
  const delivered = new Promise<void>((settle) => {
    resolve = settle;
  });
  return {
    onMessage: (message) => {
      if (message.type === "result") resolve();
    },
    delivered,
  };
}

const ALLOW: CanUseToolLike = async (_n, input) =>
  ({ behavior: "allow", updatedInput: input });

const emptyPrompt = (async function* (): AsyncGenerator<SdkUserMessage> {})();

/** Let the scenario announce its task, then stop it by the id it announced. */
const stopTheLiveTask = async (
  query: { stopTask: (id: string) => Promise<void> },
  _prompts: unknown,
  messages: Record<string, unknown>[],
): Promise<void> => {
  for (let i = 0; i < 8; i++) await new Promise((r) => setImmediate(r));
  const started = messages.find((m) => m.subtype === "task_started");
  if (started === undefined) throw new Error("the scenario announced no task to stop");
  await query.stopTask(String(started.task_id));
};

describe("the session's opening facts", () => {
  it("opens with a system:init before any turn", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"]);

    // Assert
    expect(driven.messages[0]).toMatchObject({ type: "system", subtype: "init" });
  });

  it("reports the pre-minted session id on a fresh start", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"]);

    // Assert
    expect((driven.messages[0] as { session_id?: string }).session_id).toBe("sess-fake-1");
  });

  it("reports the RESUMED id on a resume, and re-emits no history", async () => {
    // Arrange. Verified real behavior: context restores, no history messages
    // come back through the stream.
    const driven = await driveScenario([], { resume: "sess-resumed-9" });

    // Act + Assert
    expect({
      init: (driven.messages[0] as { session_id?: string }).session_id,
      total: driven.messages.length,
    }).toEqual({ init: "sess-resumed-9", total: 1 });
  });

  it("names the init's model and permission mode from the options", async () => {
    // Arrange + Act
    const driven = await driveScenario([], {
      opts: { model: "fake-haiku-4-5", permissionMode: "acceptEdits" },
    });

    // Assert
    expect(driven.messages[0]).toMatchObject({ model: "fake-haiku-4-5", permissionMode: "acceptEdits" });
  });
});

describe("the turn loop", () => {
  it("writes the queue-operation line before the prompt line", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"]);
    const lines = driven.transcript();

    // Assert
    expect(lines.slice(0, 2).map((l) => l.type)).toEqual(["queue-operation", "user"]);
  });

  it("stamps the prompt record with the permission mode and promptSource", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"]);

    // Assert
    expect(driven.transcript()[1]).toMatchObject({
      type: "user",
      permissionMode: "default",
      promptSource: "sdk",
    });
  });

  it("ends every turn with exactly one result message", async () => {
    // Arrange + Act
    const driven = await driveScenario(["one", "two", "three"]);

    // Assert
    expect(ofType(driven, "result")).toHaveLength(3);
  });

  it("numbers turns cumulatively on the result", async () => {
    // Arrange + Act
    const driven = await driveScenario(["one", "two"]);

    // Assert
    expect(ofType(driven, "result").map((r) => r.num_turns)).toEqual([1, 2]);
  });

  it("writes a turn_duration record at each turn's end", async () => {
    // Arrange + Act
    const driven = await driveScenario(["one", "two"]);

    // Assert
    expect(
      recordsOfType(driven.transcript(), "system").filter((l) => l.subtype === "turn_duration"),
    ).toHaveLength(2);
  });

  it("ends the message stream when the prompt iterable ends", async () => {
    // Arrange + Act. The drive returns only once the iterable is exhausted, so
    // reaching this assertion at all is the fact under test.
    const driven = await driveScenario(["hello"]);

    // Assert: the last turn's result, then the idle the CLI states after it.
    expect(driven.messages.slice(-2)).toMatchObject([
      { type: "result" },
      { type: "system", subtype: "session_state_changed", state: "idle" },
    ]);
  });
});

/**
 * THE SESSION STATE THE MOCKED VENDOR STATES (sdk.d.ts
 * `session_state_changed`), as the real CLI states it under
 * CLAUDE_CODE_EMIT_SESSION_STATE_EVENTS: running from a turn's start, idle
 * only once no turn runs, no background task runs and no notification turn is
 * owed. The shim's stand-down guard reads exactly this.
 */
describe("the session state", () => {
  /** Every state the drive stated, in order. */
  function states(driven: Driven): string[] {
    return driven.messages
      .filter((m) => m.type === "system" && (m as { subtype?: string }).subtype === "session_state_changed")
      .map((m) => (m as { state?: string }).state ?? "");
  }

  it("states running at a turn's start and idle after its result", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"]);

    // Assert
    expect(states(driven)).toEqual(["running", "idle"]);
  });

  it("states running before the turn's first reply", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"]);

    // Assert
    const running = driven.messages.findIndex((m) => (m as { state?: string }).state === "running");
    const firstReply = driven.messages.findIndex((m) => m.type === "assistant");
    expect(running).toBeLessThan(firstReply);
  });

  it("stays running after the result while a background task runs", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!bash-detach-live"]);

    // Assert
    expect(states(driven)).toEqual(["running"]);
  });

  it("states nothing between two turns that leave nothing running", async () => {
    // Arrange + Act
    const driven = await driveScenario(["one", "two"]);

    // Assert
    expect(states(driven)).toEqual(["running", "idle", "running", "idle"]);
  });
});

/**
 * THE SEND A TURN ANSWERS, echoed as the vendor does (sdk.d.ts
 * `user_message_uuid`): the first top-level stream event, the first top-level
 * assistant message and the result — and nothing else, and nothing at all for
 * a send that carried no client uuid.
 */
describe("the echo of the send a turn answers", () => {
  /** Every message of the drive that carries the echo. */
  const echoed = (messages: readonly unknown[]): Record<string, unknown>[] =>
    (messages as Record<string, unknown>[]).filter((message) => "user_message_uuid" in message);

  it("stamps exactly the first stream event, the first assistant message and the result", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"], { clientUuids: ["client-send-1"] });

    // Assert
    expect(echoed(driven.messages).map((message) => message.type)).toEqual(["stream_event", "assistant", "result"]);
  });

  it("names the send's own uuid in both the field and the list", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"], { clientUuids: ["client-send-1"] });

    // Assert
    expect(theResult(driven)).toMatchObject({
      user_message_uuid: "client-send-1",
      user_message_uuids: ["client-send-1"],
    });
  });

  it("stamps nothing for a send that carried no client uuid", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"]);

    // Assert
    expect(echoed(driven.messages)).toEqual([]);
  });

  it("stamps each turn with its OWN send", async () => {
    // Arrange + Act
    const driven = await driveScenario(["one", "two"], { clientUuids: ["client-send-1", "client-send-2"] });

    // Assert
    expect(ofType(driven, "result").map((line) => line.user_message_uuid)).toEqual([
      "client-send-1",
      "client-send-2",
    ]);
  });
});

/**
 * A PEER MESSAGE ON STDIN (an agent's prompt the shim delivers as another
 * session's message): the CLI decides at once whether it queues or holds it,
 * and a queued one's turn echoes no client uuid, its lifecycle naming it.
 */
describe("a peer message on the input", () => {
  const PEER = { from: "agent-repl:parser-fix", fromMode: "prompting" };
  const lifecycles = (driven: { messages: readonly unknown[] }): string[] =>
    (driven.messages as Record<string, unknown>[])
      .filter((message) => message.type === "command_lifecycle")
      .map((message) => `${String(message.command_uuid)}:${String(message.state)}`);

  it("queues a peer message of this session's class, then starts and completes it", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"], { clientUuids: ["peer-send-1"], peerOrigins: [PEER] });

    // Assert
    expect(lifecycles(driven)).toEqual(["peer-send-1:queued", "peer-send-1:started", "peer-send-1:completed"]);
  });

  it("echoes no client uuid on a peer message's turn", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"], { clientUuids: ["peer-send-1"], peerOrigins: [PEER] });

    // Assert
    expect((driven.messages as Record<string, unknown>[]).filter((message) => "user_message_uuid" in message)).toEqual([]);
  });

  it("runs the envelope's body as the turn's prompt", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"], { clientUuids: ["peer-send-1"], peerOrigins: [PEER] });

    // Assert
    expect(recordsOfType(driven.transcript(), "user")[0]?.origin).toMatchObject({ kind: "peer", hostInjected: true, body: "hello" });
  });

  it("files the record whole, meta, under the client uuid", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"], { clientUuids: ["peer-send-1"], peerOrigins: [PEER] });

    // Assert
    expect(recordsOfType(driven.transcript(), "user")[0]).toMatchObject({ uuid: "peer-send-1", isMeta: true });
  });

  it("HOLDS a peer message whose sender's class is not this session's, and runs nothing", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"], {
      clientUuids: ["peer-send-1"],
      peerOrigins: [{ from: "agent-repl:parser-fix", fromMode: "bypass" }],
    });

    // Assert
    expect([ofType(driven, "system", "peer_message_hold"), ofType(driven, "result")]).toEqual([
      [expect.objectContaining({ state: "held", message_uuid: "peer-send-1", lane: "stdin", cause: "mode-mismatch" })],
      [],
    ]);
  });

  it("HOLDS an undeclared sender's message while this session bypasses", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"], {
      clientUuids: ["peer-send-1"],
      peerOrigins: [{ from: "agent-repl:parser-fix" }],
      opts: { permissionMode: "bypassPermissions" },
    });

    // Assert
    expect(ofType(driven, "system", "peer_message_hold")).toEqual([expect.objectContaining({ cause: "no-mode-asserted" })]);
  });

  it("emits no lifecycle for an ordinary send", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"], { clientUuids: ["client-send-1"] });

    // Assert
    expect(lifecycles(driven)).toEqual([]);
  });
});

describe("the block split", () => {
  it("emits one assistant message per block, all sharing the message id", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"]);
    const assistants = ofType(driven, "assistant");

    // Assert. The default prose scenario emits four blocks.
    expect({
      count: assistants.length,
      ids: new Set(assistants.map((a) => (a.message as { id: string }).id)).size,
    }).toEqual({ count: 4, ids: 1 });
  });

  it("writes one transcript line per block, chained in block order", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"]);
    const assistantLines = recordsOfType(driven.transcript(), "assistant");

    // Assert
    expect(assistantLines.map((l, i) => l.parentUuid === (i === 0 ? undefined : assistantLines[i - 1]?.uuid))
      .slice(1)).toEqual([true, true, true]);
  });

  it("gives every split line the SAME usage, so block 0 can carry it", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"]);
    const usages = ofType(driven, "assistant").map((a) =>
      JSON.stringify((a.message as { usage: unknown }).usage),
    );

    // Assert
    expect(new Set(usages).size).toBe(1);
  });

  it("streams a signature delta for a WITHHELD thinking block", async () => {
    // Arrange + Act. A withheld block is an empty `thinking` with a signature;
    // the signature delta is what says the reasoning existed.
    const driven = await driveScenario(["hello"]);
    const deltas = ofType(driven, "stream_event")
      .map((m) => (m.event as { delta?: { type?: string } }).delta?.type)
      .filter((t) => t !== undefined);

    // Assert
    expect(deltas).toContain("signature_delta");
  });

  it("streams two text deltas per text block, never one", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hi"]);
    const textDeltas = ofType(driven, "stream_event").filter(
      (m) => (m.event as { delta?: { type?: string } }).delta?.type === "text_delta",
    );

    // Assert. Two text blocks in the prose scenario, two deltas each.
    expect(textDeltas.length).toBe(4);
  });

  it("frames every response with message_start and message_stop", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hi"]);
    const events = ofType(driven, "stream_event").map((m) => (m.event as { type: string }).type);

    // Assert
    expect({ first: events[0], last: events.at(-1) }).toEqual({
      first: "message_start",
      last: "message_stop",
    });
  });

  it("stamps ttft_ms on the message_start and nowhere else", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hi"]);
    const stamped = ofType(driven, "stream_event").filter((m) => m.ttft_ms !== undefined);

    // Assert
    expect(stamped.map((m) => (m.event as { type: string }).type)).toEqual(["message_start"]);
  });
});

describe("message ids", () => {
  it("mints ids unique to the created query", async () => {
    // Arrange. Two queries in one process must not share an id: the store keys
    // token utilization by session plus api message id, and a session outlives
    // its shim.
    const first = await driveScenario(["hi"]);
    const second = await driveScenario(["hi"]);
    const idOf = (d: typeof first) =>
      (ofType(d, "assistant")[0]?.message as { id: string } | undefined)?.id;

    // Act + Assert
    expect(idOf(first)).not.toBe(idOf(second));
  });

  it("keeps the id recognizable as a fake one", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hi"]);

    // Assert
    expect((ofType(driven, "assistant")[0]?.message as { id: string }).id).toMatch(
      /^msg_fake_[0-9a-f]{8}_\d+$/,
    );
  });

  it("mints its ids under an injected spawn tag, so a golden drive is repeatable", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hi"], { opts: { spawnTag: "g0000000" } });

    // Assert
    expect((ofType(driven, "assistant")[0]?.message as { id: string }).id).toBe("msg_fake_g0000000_1");
  });
});

describe("interrupt", () => {
  it("answers a representative receipt rather than undefined", async () => {
    // Arrange. SDK 0.3.220 always answers with one; `undefined` would model a
    // CLI the shim no longer ships against.
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act + Assert
    await expect(query.interrupt()).resolves.toEqual({ still_queued: [] });
  });

  it("ends a parked turn with an aborted_streaming error result and no content", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!hold"], {
      during: async (query) => {
        // Give the hold time to arm its park before the stop lands.
        await new Promise((r) => setImmediate(r));
        await new Promise((r) => setImmediate(r));
        await query.interrupt();
      },
    });

    // Assert
    expect(theResult(driven)).toMatchObject({
      subtype: "error_during_execution",
      is_error: true,
      terminal_reason: "aborted_streaming",
    });
  });

  it("marks the in-flight assistant message aborted when the interrupt lands mid-tool", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!interrupt"], {
      during: async (query) => {
        await new Promise((r) => setImmediate(r));
        await new Promise((r) => setImmediate(r));
        await query.interrupt();
      },
    });

    // Assert
    expect(ofType(driven, "assistant")[0]).toMatchObject({ aborted: true });
  });

  it("reports the tool result as interrupted when the interrupt lands mid-tool", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!interrupt"], {
      during: async (query) => {
        await new Promise((r) => setImmediate(r));
        await new Promise((r) => setImmediate(r));
        await query.interrupt();
      },
    });

    // Assert
    expect(ofType(driven, "user")[0]?.tool_use_result).toMatchObject({ interrupted: true });
  });
});

/**
 * The CLI's interrupt, both ways the consumer can declare it. `!cancel-all`
 * leaves two background agents and a background shell live after its turn.
 */
describe("interrupt and the per-task stop declaration", () => {
  /** Wait for `!cancel-all`'s turn to conclude, then interrupt. */
  const interruptAfterTheTurn = async (
    query: { interrupt: () => Promise<unknown> },
    _prompts: unknown,
    messages: Record<string, unknown>[],
  ): Promise<void> => {
    for (let i = 0; i < 64 && !messages.some((m) => m.type === "result"); i++) {
      await new Promise((r) => setImmediate(r));
    }
    if (!messages.some((m) => m.type === "result")) throw new Error("the turn never concluded");
    await query.interrupt();
  };

  /** Every task id the drive started, by kind. */
  const started = (driven: Awaited<ReturnType<typeof driveScenario>>, kind: string): string[] =>
    driven.messages
      .filter((m) => (m as Record<string, unknown>).subtype === "task_started")
      .filter((m) => (m as Record<string, unknown>).task_type === kind)
      .map((m) => String((m as Record<string, unknown>).task_id));

  /** Every task id the drive reported stopped. */
  const stopped = (driven: Awaited<ReturnType<typeof driveScenario>>): string[] =>
    driven.messages
      .filter((m) => (m as Record<string, unknown>).subtype === "task_notification")
      .filter((m) => (m as Record<string, unknown>).status === "stopped")
      .map((m) => String((m as Record<string, unknown>).task_id));

  it("spares every background task when the per-task stop is declared", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!cancel-all"], {
      opts: { perTaskStopAffordance: true },
      during: interruptAfterTheTurn,
    });

    // Assert
    expect(stopped(driven)).toEqual([]);
  });

  it("stops every background agent when the per-task stop is not declared", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!cancel-all"], { during: interruptAfterTheTurn });

    // Assert
    expect(stopped(driven)).toEqual(started(driven, "local_agent"));
  });

  it("leaves a background shell running even when the per-task stop is not declared", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!cancel-all"], { during: interruptAfterTheTurn });

    // Assert
    expect(stopped(driven)).not.toContain(started(driven, "local_bash")[0]);
  });
});

describe("getSettings", () => {
  afterEach(() => {
    vi.unstubAllEnvs();
  });

  it("states the default level for a model that takes one", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });
    // Act
    const settings = await query.getSettings();
    // Assert
    expect(settings.applied.effort).toBe(FAKE_DEFAULT_EFFORT);
    query.close();
  });

  it("states the level applyFlagSettings asked for", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });
    await query.applyFlagSettings({ effortLevel: "low" });
    // Act
    const settings = await query.getSettings();
    // Assert
    expect(settings.applied.effort).toBe("low");
    query.close();
  });

  it("states no level for a model that takes none", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u", model: "fake-haiku-4-5" });
    // Act
    const settings = await query.getSettings();
    // Assert
    expect(settings.applied.effort).toBeNull();
    query.close();
  });

  it("refuses under the get_settings lever", async () => {
    // Arrange
    vi.stubEnv("AGENT_REPL_FAKE_REFUSE", "get_settings");
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });
    // Act / Assert
    await expect(query.getSettings()).rejects.toThrow(/refused get_settings/);
    query.close();
  });
});

describe("a vendor gone at boot", () => {
  afterEach(() => {
    vi.unstubAllEnvs();
  });

  it.each(["start-error-result", "start-auth-error", "start-eof"])(
    "fails its control calls under %s, as a gone process does",
    async (lever) => {
      // Arrange
      vi.stubEnv("AGENT_REPL_FAKE_REFUSE", lever);
      const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

      // Act + Assert
      await expect(query.supportedModels()).rejects.toThrow(/exited at boot/);
      query.close();
    },
  );

  it("delivers what it wrote before the control call fails", async () => {
    // Arrange: the refusal's error result is the stream's first message.
    vi.stubEnv("AGENT_REPL_FAKE_REFUSE", "start-error-result");
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });
    const order: string[] = [];

    // Act
    const control = query.supportedModels().catch(() => order.push("control failed"));
    const first = query[Symbol.asyncIterator]()
      .next()
      .then(() => order.push("message read"));
    await Promise.all([control, first]);

    // Assert
    expect(order).toEqual(["message read", "control failed"]);
    query.close();
  });
});

describe("the auto-compaction a mocked vendor starts with", () => {
  it.each([
    { name: "off, as the shim started it", autoCompaction: "off" as const, want: false },
    { name: "on, as the shim started it", autoCompaction: "on" as const, want: true },
    { name: "on, when the shim stated none", autoCompaction: undefined, want: true },
  ])("is $name, on its session-start record", ({ autoCompaction, want }) => {
    // Arrange
    const from = logRecordsSince(0).length;

    // Act
    const query = createFakeQuery(emptyPrompt, ALLOW, {
      sessionId: "s",
      newUuid: () => "u",
      ...(autoCompaction === undefined ? {} : { autoCompaction }),
    });

    // Assert
    const record = logRecordsSince(0)
      .slice(from)
      .find((candidate) => candidate.message === "fake vendor session STARTED");
    expect(record?.context.auto_compact_enabled).toBe(want);
    query.close();
  });
});

describe("applyFlagSettings", () => {
  afterEach(() => {
    vi.unstubAllEnvs();
  });

  it("takes an effort level", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act
    const applied = query.applyFlagSettings({ effortLevel: "high" });

    // Assert
    await expect(applied).resolves.toBeUndefined();
    query.close();
  });

  it("takes an auto-compaction setting, stating what it held and what it holds now", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });
    const from = logRecordsSince(0).length;

    // Act
    await query.applyFlagSettings({ autoCompactEnabled: false });

    // Assert
    const record = logRecordsSince(0)
      .slice(from)
      .find((candidate) => candidate.message === "fake vendor auto-compaction changed");
    expect(record?.context).toMatchObject({ previous_auto_compact_enabled: true, auto_compact_enabled: false });
    query.close();
  });

  it("refuses under the apply_flag_settings lever", async () => {
    // Arrange
    vi.stubEnv("AGENT_REPL_FAKE_REFUSE", "apply_flag_settings");
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act
    const applied = query.applyFlagSettings({ effortLevel: "high" });

    // Assert
    await expect(applied).rejects.toThrow(/refused the flag settings/);
    query.close();
  });
});

describe("setModel", () => {
  it("makes the NEXT assistant message report the new model", async () => {
    // Arrange + Act
    // The second prompt is fed AFTER the switch, because a turn already in
    // flight keeps the model it started on — which is the behavior being pinned.
    const driven = await driveScenario(["one"], {
      during: async (query, prompts) => {
        for (let i = 0; i < 4; i++) await new Promise((r) => setImmediate(r));
        await query.setModel("fake-haiku-4-5");
        prompts.push("two");
        for (let i = 0; i < 4; i++) await new Promise((r) => setImmediate(r));
      },
    });
    const models = ofType(driven, "assistant").map((a) => (a.message as { model: string }).model);

    // Assert. The first turn answered on the default, the last on the new one.
    expect({ first: models[0], last: models.at(-1) }).toEqual({
      first: "fake-opus-4-8",
      last: "fake-haiku-4-5",
    });
  });

  it("emits the declared session_state_changed beat", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });
    const seen: unknown[] = [];
    const drain = (async () => {
      for await (const m of query) seen.push(m);
    })();

    // Act
    await query.setModel("fake-sonnet-5");
    query.close();
    await drain;

    // Assert. `sdk.d.ts` declares NO model_changed message; this is the closest
    // declared signal and the assistant message is the real evidence.
    expect(seen.some((m) => (m as { subtype?: string }).subtype === "session_state_changed")).toBe(true);
  });

  it("restores the default model when called with no argument", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, {
      sessionId: "s",
      newUuid: () => "u",
      model: "fake-haiku-4-5",
    });

    // Act + Assert. Resolving without raising is the contract; the model the
    // next response reports is covered by the turn test above.
    await expect(query.setModel()).resolves.toBeUndefined();
  });
});

describe("setPermissionMode", () => {
  it("announces the new mode on a status message", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });
    const seen: Record<string, unknown>[] = [];
    const drain = (async () => {
      for await (const m of query) seen.push(m);
    })();

    // Act
    await query.setPermissionMode("plan");
    query.close();
    await drain;

    // Assert
    expect(seen.find((m) => m.subtype === "status")).toMatchObject({ permissionMode: "plan" });
  });

  it("makes the next prompt record carry the new mode", async () => {
    // Arrange + Act
    const driven = await driveScenario(["one"], {
      during: async (query, prompts) => {
        for (let i = 0; i < 4; i++) await new Promise((r) => setImmediate(r));
        await query.setPermissionMode("acceptEdits");
        prompts.push("two");
        for (let i = 0; i < 4; i++) await new Promise((r) => setImmediate(r));
      },
    });
    const prompts = recordsOfType(driven.transcript(), "user").filter((l) => l.promptSource === "sdk");

    // Assert
    expect(prompts.at(-1)).toMatchObject({ permissionMode: "acceptEdits" });
  });
});

describe("the catalogs", () => {
  const query = () => createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

  it("offers at least three models with differing capabilities", async () => {
    // Arrange + Act
    const models = await query().supportedModels();

    // Assert
    expect({
      count: models.length,
      distinctEffortSupport: new Set(models.map((m) => m.supportsEffort)).size,
      distinctFastMode: new Set(models.map((m) => m.supportsFastMode)).size,
      distinctAutoMode: new Set(models.map((m) => m.supportsAutoMode)).size,
    }).toEqual({ count: FAKE_MODELS.length, distinctEffortSupport: 2, distinctFastMode: 2, distinctAutoMode: 2 });
  });

  it("carries an alias row whose resolvedModel names a concrete one", async () => {
    // Arrange + Act
    const models = await query().supportedModels();
    const alias = models.find((m) => m.resolvedModel !== undefined);

    // Assert
    expect(models.some((m) => m.value === alias?.resolvedModel)).toBe(true);
  });

  it("answers the vendor-owned slash set with argument hints", async () => {
    // Arrange + Act
    const commands = await query().supportedCommands();

    // Assert
    expect(commands.map((c) => c.name)).toEqual(
      expect.arrayContaining(["clear", "compact", "context", "status", "model", "usage"]),
    );
  });

  it("offers /cost as an ALIAS of /usage rather than its own command", async () => {
    // Arrange + Act
    const commands = await query().supportedCommands();

    // Assert
    expect({
      ownCommand: commands.some((c) => c.name === "cost"),
      alias: commands.find((c) => c.name === "usage")?.aliases,
    }).toEqual({ ownCommand: false, alias: ["cost", "stats"] });
  });

  it("omits /agents and /help, which never reach the shim", async () => {
    // Arrange + Act
    const commands = await query().supportedCommands();

    // Assert
    expect(commands.map((c) => c.name)).not.toEqual(expect.arrayContaining(["agents", "help"]));
  });

  it("answers the subagent catalog", async () => {
    // Arrange + Act + Assert
    await expect(query().supportedAgents()).resolves.toEqual(FAKE_AGENTS);
  });

  it("reports every declared MCP health across the catalog", async () => {
    // Arrange + Act
    const servers = await query().mcpServerStatus();

    // Assert
    expect(new Set(servers.map((s) => s.status))).toEqual(
      new Set(["connected", "failed", "needs-auth", "pending", "disabled"]),
    );
  });

  it("answers accountInfo", async () => {
    // Arrange + Act + Assert
    await expect(query().accountInfo()).resolves.toEqual(FAKE_ACCOUNT_INFO);
  });

  it("answers initializationResult with the same catalogs", async () => {
    // Arrange + Act
    const init = await query().initializationResult();

    // Assert
    expect({ commands: init.commands.length, models: init.models.length }).toEqual({
      commands: FAKE_COMMANDS.length,
      models: FAKE_MODELS.length,
    });
  });
});

describe("getContextUsage", () => {
  it("answers every declared field, optional ones included", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act
    const usage = await query.getContextUsage();

    // Assert
    expect(Object.keys(usage).sort()).toEqual(
      [
        "agents", "apiUsage", "autoCompactThreshold", "categories", "deferredBuiltinTools",
        "gridRows", "isAutoCompactEnabled", "maxTokens", "mcpTools", "memoryFiles",
        "messageBreakdown", "model", "percentage", "rawMaxTokens", "skills", "slashCommands",
        "systemPromptSections", "systemTools", "totalTokens",
      ].sort(),
    );
  });

  it("marks at least one category deferred", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act
    const usage = await query.getContextUsage();

    // Assert
    expect(usage.categories.some((c) => c.isDeferred === true)).toBe(true);
  });

  it("reports the model currently in force", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, {
      sessionId: "s",
      newUuid: () => "u",
      model: "fake-sonnet-5",
    });

    // Act + Assert
    expect((await query.getContextUsage()).model).toBe("fake-sonnet-5");
  });
});

describe("the plan-usage verb's clock", () => {
  it("reads no clock to answer", async () => {
    // Arrange: a clock that advances one millisecond per read, as the goldens' does.
    let reads = 0;
    const query = createFakeQuery(emptyPrompt, ALLOW, {
      sessionId: "s",
      newUuid: () => "u",
      nowMs: () => 1_800_000_000_000 + reads++,
    });
    const before = reads;

    // Act
    await query.usage_EXPERIMENTAL_MAY_CHANGE_DO_NOT_RELY_ON_THIS_API_YET({ skipBehaviors: true });

    // Assert
    expect(reads - before).toBe(0);
  });
});

describe("stopTask", () => {
  it("accepts a task it never started as an idempotent no-op", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act + Assert
    await expect(query.stopTask("b-nonexistent")).resolves.toBeUndefined();
  });

  it("emits a stopped task_notification for a live task", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!bash-detach-live"], { during: stopTheLiveTask });

    // Assert
    expect(ofType(driven, "system", "task_notification")).toMatchObject([{ status: "stopped" }]);
  });

  it("terminates a stopped shell's spool with EXIT=143", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!bash-detach-live"], { during: stopTheLiveTask });
    const taskId = String(ofType(driven, "system", "task_started")[0]?.task_id);

    // Assert. The EXIT line is the tailer's ONLY signal that the run ended.
    expect(driven.spool(taskId)).toContain("EXIT=143");
  });

  it("re-announces the shrunk live set, because the payload is REPLACE semantics", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!bash-detach-live"], { during: stopTheLiveTask });
    const announcements = ofType(driven, "system", "background_tasks_changed");

    // Assert
    expect((announcements.at(-1)?.tasks as unknown[])).toEqual([]);
  });

  it("writes the agents_killed record when the last live item goes", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!bash-detach-live"], { during: stopTheLiveTask });

    // Assert. The record states that the SET emptied, which no single stop knows.
    expect(
      recordsOfType(driven.transcript(), "system").some((l) => l.subtype === "agents_killed"),
    ).toBe(true);
  });
});

describe("backgroundTasks", () => {
  it("answers true with no tool call: the SDK backgrounds every foreground task", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act + Assert
    await expect(query.backgroundTasks()).resolves.toBe(true);
  });

  it("answers false for a tool call that matches no foreground task", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act + Assert
    await expect(query.backgroundTasks("toolu_absent")).resolves.toBe(false);
  });
});

/**
 * THE CANCEL OF A QUEUED MESSAGE (`cancel_async_message`): a message still
 * queued is dropped and never runs; one a turn already took is kept.
 */
describe("cancelAsyncMessage", () => {
  afterEach(() => {
    vi.unstubAllEnvs();
  });

  it("drops a message still queued behind the running turn, which then never runs", async () => {
    // Arrange
    let answer: boolean | undefined;

    // Act
    const driven = await driveScenario(["one", "two"], {
      clientUuids: ["ua", "ub"],
      during: async (query) => {
        answer = await query.cancelAsyncMessage("ub");
      },
    });

    // Assert
    expect([answer, ofType(driven, "result").length]).toEqual([true, 1]);
  });

  it("keeps a message a turn already took, answering false", async () => {
    // Arrange
    let answer: boolean | undefined;

    // Act
    const result = resultDelivered();
    await driveScenario(["one"], {
      clientUuids: ["ua"],
      onMessage: result.onMessage,
      during: async (query) => {
        await result.delivered;
        answer = await query.cancelAsyncMessage("ua");
      },
    });

    // Assert
    expect(answer).toBe(false);
  });

  it("refuses the cancel when told to refuse cancel_async_message", async () => {
    // Arrange
    vi.stubEnv("AGENT_REPL_FAKE_REFUSE", "cancel_async_message");
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act / Assert
    await expect(query.cancelAsyncMessage("ua")).rejects.toThrow(/refused cancel_async_message/);
  });
});

describe("streamInput and close", () => {
  it("accepts a second input stream rather than refusing a verb that exists", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act + Assert
    await expect(query.streamInput((async function* () {})() as never)).resolves.toBeUndefined();
  });

  it("ends the message stream on close", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });
    const seen: unknown[] = [];

    // Act
    const drain = (async () => {
      for await (const m of query) seen.push(m);
    })();
    query.close();
    await drain;

    // Assert
    expect(seen).toHaveLength(1);
  });

  it("ends the message stream when the abort signal fires", async () => {
    // Arrange
    const controller = new AbortController();
    const query = createFakeQuery(emptyPrompt, ALLOW, {
      sessionId: "s",
      newUuid: () => "u",
      abortSignal: controller.signal,
    });
    const seen: unknown[] = [];

    // Act
    const drain = (async () => {
      for await (const m of query) seen.push(m);
    })();
    controller.abort();
    await drain;

    // Assert
    expect(seen).toHaveLength(1);
  });
});

/**
 * Resolve once the fake has logged that a turn PARKED on its gate.
 *
 * Yields through the macrotask queue rather than sleeping: every tick is work
 * the drive actually did, so the wait is bounded by the mock's progress and not
 * by how loaded the machine is.
 */
async function untilParked(): Promise<void> {
  const parked = (): boolean => logRecordsSince(0).some((record) => record.message.includes("PARKED on its gate"));
  for (let i = 0; i < 1_000; i++) {
    if (parked()) return;
    await new Promise((resolve) => setImmediate(resolve));
  }
  throw new Error("the fake never parked on its gate");
}

describe("the turn gate", () => {
  it("parks a turn whose text matches the gate and releases it when the path appears", async () => {
    // Arrange
    const { mkdtempSync, writeFileSync } = await import("node:fs");
    const { tmpdir } = await import("node:os");
    const dir = mkdtempSync(join(tmpdir(), "fake-gate-"));
    const gate = join(dir, "open");
    process.env[TURN_GATE_PATH_ENV] = gate;
    process.env[TURN_GATE_TEXT_ENV] = "gated turn";
    let released = false;

    try {
      // Act
      const driven = await driveScenario(["gated turn"], {
        during: async () => {
          // Wait for the PARK to be a FACT, not for wall-clock time. A real
          // timer here makes the test's duration a function of machine load
          // (it once blew the 2500ms bound under four concurrent suites);
          // the mock's own park record is the deterministic edge, and the
          // gate's level-then-edge check makes an early release safe anyway.
          await untilParked();
          released = true;
          writeFileSync(gate, "");
        },
      });

      // Assert. The turn ends the ORDINARY way, not through an interrupt.
      expect({ released, subtype: theResult(driven).subtype }).toEqual({
        released: true,
        subtype: "success",
      });
    } finally {
      delete process.env[TURN_GATE_PATH_ENV];
      delete process.env[TURN_GATE_TEXT_ENV];
    }
  });

  it("does not park a turn whose text does not match the gate", async () => {
    // Arrange
    process.env[TURN_GATE_PATH_ENV] = "/nonexistent/gate";
    process.env[TURN_GATE_TEXT_ENV] = "some other text";

    try {
      // Act + Assert. It completes rather than hanging.
      const driven = await driveScenario(["hello"]);
      expect(theResult(driven).subtype).toBe("success");
    } finally {
      delete process.env[TURN_GATE_PATH_ENV];
      delete process.env[TURN_GATE_TEXT_ENV];
    }
  });
});

describe("the spool root", () => {
  it("defaults to the vendor's /tmp/claude-<uid>", () => {
    // Arrange + Act + Assert
    expect(defaultSpoolRoot()).toMatch(/^\/tmp\/claude-\d+$/);
  });

  it("honors the env override", async () => {
    // Arrange
    const { mkdtempSync } = await import("node:fs");
    const { tmpdir } = await import("node:os");
    const root = mkdtempSync(join(tmpdir(), "fake-spool-env-"));
    process.env[SPOOL_ROOT_ENV] = root;

    try {
      // Act
      const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });
      query.close();

      // Assert. Constructing without raising against the override is the fact;
      // the path shape itself is pinned in vendor-files.test.ts.
      expect(process.env[SPOOL_ROOT_ENV]).toBe(root);
    } finally {
      delete process.env[SPOOL_ROOT_ENV];
    }
  });
});

describe("the e2e failure marker", () => {
  it("fails a turn whose prompt merely CONTAINS the marker", async () => {
    // Arrange + Act
    const driven = await driveScenario([`please do the thing ${FAIL_TURN_MARKER} thanks`]);

    // Assert
    expect(theResult(driven)).toMatchObject({ subtype: "error_during_execution", is_error: true });
  });

  it("emits no assistant content on the failing turn", async () => {
    // Arrange + Act
    const driven = await driveScenario([`x ${FAIL_TURN_MARKER}`]);

    // Assert. A blank bubble on every frontend is what fabricating one costs.
    expect(ofType(driven, "assistant")).toHaveLength(0);
  });
});

describe("MCP arm switching", () => {
  it("narrows the catalog when a scenario asks it to", async () => {
    // Arrange
    let servers: unknown[] = [];

    // Act
    await driveScenario(["!mcp-healthy"], {
      during: async (query) => {
        for (let i = 0; i < 4; i++) await new Promise((r) => setImmediate(r));
        servers = await query.mcpServerStatus();
      },
    });

    // Assert
    expect(servers).toHaveLength(1);
  });

  it("restores the full catalog when a scenario asks it to", async () => {
    // Arrange
    let servers: unknown[] = [];

    // Act
    await driveScenario(["!mcp-healthy", "!mcp-all"], {
      during: async (query) => {
        for (let i = 0; i < 8; i++) await new Promise((r) => setImmediate(r));
        servers = await query.mcpServerStatus();
      },
    });

    // Assert
    expect(servers).toHaveLength(FAKE_MCP_SERVERS.length);
  });
});

describe("a task's spool, from the moment the task starts", () => {
  it("names the spool on task_started, so a tailer learns the path from the start", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!bash-timeout"]);
    const started = ofType(driven, "system", "task_started")[0];

    // Assert.
    expect(String(started?.output_file)).toMatch(/\/tasks\/b[0-9a-z]+\.output$/);
  });

  it("CREATES the spool for a run that timed out, which no scenario line opens", async () => {
    // A run that ends by timing out or by being cancelled never writes output
    // of its own; without the file the tailer has nothing to open at all.
    const driven = await driveScenario(["!bash-timeout"]);
    const taskId = String(ofType(driven, "system", "task_started")[0]?.task_id);

    // Assert.
    expect(driven.spool(taskId)).not.toBeNull();
  });

  it("creates a spool for every item of a fan-wide cancel", async () => {
    // Arrange + Act
    const driven = await driveScenario(["!cancel-all"]);
    const taskIds = ofType(driven, "system", "task_started").map((m) => String(m.task_id));

    // Assert.
    expect(taskIds.map((id) => driven.spool(id) !== null)).toEqual([true, true, true]);
  });
});

describe("the prompt record's uuid", () => {
  it("is the send's client uuid, as the CLI files a named streaming-input message", async () => {
    // Arrange + Act
    const driven = await driveScenario(["hello"], { clientUuids: ["client-send-1"] });

    // Assert
    expect(recordsOfType(driven.transcript(), "user").map((line) => line.uuid)).toEqual(["client-send-1"]);
  });
});

describe("a truncating resume and file checkpointing", () => {
  afterEach(() => {
    vi.unstubAllEnvs();
  });

  /** A world whose resumed session's transcript holds `lines`. */
  function world(lines: Record<string, unknown>[]): { configDir: string; cwd: string; file: string } {
    const root = mkdtempSync(join(tmpdir(), "fake-rollback-"));
    const configDir = join(root, "cfg");
    const cwd = join(root, "workspace");
    const file = writeTranscript(configDir, cwd, "sess-r", lines);
    return { configDir, cwd, file };
  }

  const user = (uuid: string, parentUuid: string | null) => ({
    type: "user",
    uuid,
    parentUuid,
    message: { role: "user", content: `prompt ${uuid}` },
  });
  const assistant = (uuid: string, parentUuid: string) => ({
    type: "assistant",
    uuid,
    parentUuid,
    message: { role: "assistant", content: [{ type: "text", text: "ok" }] },
  });
  const twoTurns = () => [user("p0", null), assistant("a0", "p0"), user("p1", "a0"), assistant("a1", "p1")];

  /** A resumed fake query over `where`, fed `prompts`. */
  function resumed(
    where: { configDir: string; cwd: string },
    prompts: SdkUserMessage[],
    opts: { resumeSessionAt?: string; resumeDropsTurn?: string } = {},
  ): QueryLike {
    let counter = 0;
    return createFakeQuery(
      (async function* () {
        yield* prompts;
      })(),
      ALLOW,
      {
        cwd: where.cwd,
        configDir: where.configDir,
        sessionId: "sess-r",
        resume: "sess-r",
        newUuid: () => `n${++counter}`,
        nowMs: () => HARNESS_NOW_MS,
        ...opts,
      },
    );
  }

  async function drain(query: QueryLike): Promise<SdkMessage[]> {
    const messages: SdkMessage[] = [];
    for await (const message of query) messages.push(message);
    return messages;
  }

  const prompt = (uuid: string): SdkUserMessage =>
    ({ type: "user", message: { role: "user", content: "again" }, parent_tool_use_id: null, uuid }) as never;

  it("refuses a fork point it does not hold with an error result, then ends", async () => {
    // Arrange
    const where = world(twoTurns());

    // Act
    const messages = await drain(resumed(where, [], { resumeSessionAt: "a9" }));

    // Assert
    expect(messages.map((message) => (message as { errors?: unknown }).errors)).toEqual([
      ["No message found with message.uuid of: a9"],
    ]);
  });

  it("refuses a guarded cut over another turn's prompt in the guard's words", async () => {
    // Arrange
    const where = world(twoTurns());

    // Act
    const messages = await drain(resumed(where, [], { resumeSessionAt: "a0", resumeDropsTurn: "p9" }));

    // Assert
    const errors = (messages[0] as { errors?: string[] }).errors ?? [];
    expect(errors[0]?.startsWith(RESUME_DROPS_TURN_REFUSAL_PREFIX)).toBe(true);
  });

  it("fails its control calls once its boot refused, as a gone process does", async () => {
    // Arrange
    const where = world(twoTurns());
    const query = resumed(where, [], { resumeSessionAt: "a9" });

    // Act + Assert
    await expect(query.supportedModels()).rejects.toThrow(/exited at boot/);
  });

  it("chains the next record under the fork point after a booted cut", async () => {
    // Arrange
    const where = world(twoTurns());

    // Act
    await drain(resumed(where, [prompt("p2")], { resumeSessionAt: "a0", resumeDropsTurn: "p1" }));

    // Assert
    const lines = readFileSync(where.file, "utf8").trim().split("\n").map((line) => JSON.parse(line) as Record<string, unknown>);
    expect(lines.find((line) => line.uuid === "p2")?.parentUuid).toBe("a0");
  });

  it("leaves the parent's transcript untouched when it answers as an ephemeral fork", async () => {
    // Arrange
    const where = world(twoTurns());
    const before = readFileSync(where.file, "utf8");

    // Act
    const messages = await drain(
      createFakeQuery(
        (async function* () {
          yield prompt("p2");
        })(),
        ALLOW,
        { cwd: where.cwd, configDir: where.configDir, sessionId: "sess-r", resume: "sess-r", ephemeralFork: true, newUuid: () => "fork-1", nowMs: () => HARNESS_NOW_MS },
      ),
    );

    // Assert
    expect(messages.some((message) => message.type === "result")).toBe(true);
    expect(readFileSync(where.file, "utf8")).toBe(before);
  });

  it("answers an ephemeral fork under a session id of its own, never the parent's", async () => {
    // Arrange
    const where = world(twoTurns());

    // Act
    const messages = await drain(
      createFakeQuery(
        (async function* () {
          yield prompt("p2");
        })(),
        ALLOW,
        { cwd: where.cwd, configDir: where.configDir, sessionId: "sess-r", resume: "sess-r", ephemeralFork: true, newUuid: () => "fork-1", nowMs: () => HARNESS_NOW_MS },
      ),
    );

    // Assert
    expect(new Set(messages.map((message) => message.session_id))).toEqual(new Set(["fork-1"]));
  });

  it("writes no transcript of the minted session when it answers unpersisted", async () => {
    // Arrange: a headless inference call continues no conversation.
    const where = world(twoTurns());

    // Act
    await drain(
      createFakeQuery(
        (async function* () {
          yield prompt("p2");
        })(),
        ALLOW,
        { cwd: where.cwd, configDir: where.configDir, sessionId: "unused", unpersisted: true, newUuid: () => "inference-1", nowMs: () => HARNESS_NOW_MS },
      ),
    );

    // Assert
    expect(existsSync(transcriptPath(where.configDir, where.cwd, "inference-1"))).toBe(false);
  });

  it("answers unpersisted under a session id of its own", async () => {
    // Arrange
    const where = world(twoTurns());

    // Act
    const messages = await drain(
      createFakeQuery(
        (async function* () {
          yield prompt("p2");
        })(),
        ALLOW,
        { cwd: where.cwd, configDir: where.configDir, sessionId: "unused", unpersisted: true, newUuid: () => "inference-1", nowMs: () => HARNESS_NOW_MS },
      ),
    );

    // Assert
    expect(new Set(messages.map((message) => message.session_id))).toEqual(new Set(["inference-1"]));
  });

  it("answers a file rewind with the files the edit tools touched from the prompt on", async () => {
    // Arrange
    const where = world([
      user("p0", null),
      {
        ...assistant("a0", "p0"),
        message: { role: "assistant", content: [{ type: "tool_use", id: "t", name: "Write", input: { file_path: "/ws/x.ts" } }] },
      },
    ]);
    const query = resumed(where, []);

    // Act
    const rewind = await query.rewindFiles("p0", { dryRun: true });

    // Assert
    expect(rewind).toMatchObject({ canRewind: true, filesChanged: ["/ws/x.ts"] });
  });

  it("answers canRewind false under the rewind_files lever", async () => {
    // Arrange
    vi.stubEnv("AGENT_REPL_FAKE_REFUSE", "rewind_files");
    const where = world(twoTurns());
    const query = resumed(where, []);

    // Act
    const rewind = await query.rewindFiles("p1");

    // Assert
    expect(rewind.canRewind).toBe(false);
  });
});

describe("the task_type a monitor is typed by", () => {
  it.each([
    { kind: "monitor", word: "local_bash" },
    { kind: "local_bash", word: "local_bash" },
    { kind: "local_agent", word: "local_agent" },
    { kind: "local_workflow", word: "local_workflow" },
  ] as const)("types a $kind task as the vendor does: $word", ({ kind, word }) => {
    // Arrange, Act, Assert.
    expect(vendorTaskType(kind)).toBe(word);
  });

  it.each(["!monitor-deadline", "!monitor-persistent"])(
    "%s starts its watch as a local_bash task, with no spool, as the captures do",
    async (prompt) => {
      // Arrange, Act.
      const driven = await driveScenario([prompt]);

      // Assert.
      const started = ofType(driven, "system", "task_started") as unknown as {
        task_type?: string;
        output_file?: string;
        is_backgrounded?: boolean;
      }[];
      expect(started.map((m) => [m.task_type, m.output_file, m.is_backgrounded])).toEqual([["local_bash", undefined, undefined]]);
    },
  );

  it("names the monitor as a local_bash task on the level", async () => {
    // Arrange, Act.
    const driven = await driveScenario(["!monitor-deadline"]);

    // Assert.
    const levels = ofType(driven, "system", "background_tasks_changed") as unknown as {
      tasks: { task_type: string }[];
    }[];
    expect(levels.flatMap((level) => level.tasks.map((task) => task.task_type))).toEqual(["local_bash"]);
  });
});

/**
 * THE REMOTE CONTROL BRIDGE, offline (`enableRemoteControl`): a deterministic
 * bridge session id, a re-bind of the one it is handed, and the refusal lever.
 */
describe("enableRemoteControl", () => {
  afterEach(() => {
    vi.unstubAllEnvs();
  });

  it("answers the deterministic bridge session id of a session it was not told to re-bind", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act
    const answer = await query.enableRemoteControl(true, "parser-fix", { keepSessionOnExit: true });

    // Assert
    expect(answer.bridge_session_id).toBe(fakeBridgeSessionId("s"));
  });

  it("re-binds the bridge session it is handed", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act
    const answer = await query.enableRemoteControl(true, "parser-fix", { reattachSessionId: "session_prev" });

    // Assert
    expect(answer.bridge_session_id).toBe("session_prev");
  });

  it("records the call: its name, its re-bind and keep-on-exit", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });
    const from = logRecordsSince(0).length;

    // Act
    await query.enableRemoteControl(true, "parser-fix", { reattachSessionId: "session_prev", keepSessionOnExit: true });

    // Assert
    const record = logRecordsSince(0)
      .slice(from)
      .find((candidate) => candidate.message === "fake vendor Remote Control ON");
    expect(record?.context).toMatchObject({
      bridge_name: "parser-fix",
      reattach_bridge_session_id: "session_prev",
      keep_session_on_exit: true,
    });
  });

  it("answers nothing for an OFF", async () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act + Assert
    await expect(query.enableRemoteControl(false)).resolves.toEqual({});
  });

  it("refuses when told to refuse remote_control", async () => {
    // Arrange
    vi.stubEnv("AGENT_REPL_FAKE_REFUSE", "remote_control");
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act + Assert
    await expect(query.enableRemoteControl(true, "parser-fix")).rejects.toThrow(/refused Remote Control/);
  });
});

/** `--replay-user-messages`, offline: every message a turn takes is echoed, or none is. */
describe("the echoes of user messages", () => {
  it("echoes each send under the uuid it carried, ahead of its turn's first reply", async () => {
    // Arrange, Act
    const driven = await driveScenario(["hello"], { clientUuids: ["ua"], opts: { replayUserMessages: true } });

    // Assert
    const lines = driven.messages as unknown as Record<string, unknown>[];
    const echoAt = lines.findIndex((line) => line.type === "user" && line.isReplay === true);
    const replyAt = lines.findIndex((line) => line.type === "stream_event" || line.type === "assistant");
    expect([lines[echoAt]?.uuid, echoAt < replyAt]).toEqual(["ua", true]);
  });

  it("echoes nothing without the flag", async () => {
    // Arrange, Act
    const driven = await driveScenario(["hello"], { clientUuids: ["ua"] });

    // Assert
    expect(
      (driven.messages as unknown as Record<string, unknown>[]).filter((line) => line.isReplay === true),
    ).toEqual([]);
  });
});

/** A prompt typed on claude.ai (`injectRemotePrompt`): a turn the host never sent. */
describe("injectRemotePrompt", () => {
  it("queues nothing while the bridge is off", () => {
    // Arrange
    const query = createFakeQuery(emptyPrompt, ALLOW, { sessionId: "s", newUuid: () => "u" });

    // Act + Assert
    expect(query.injectRemotePrompt("hello")).toBeUndefined();
  });

  it("runs a turn stamped with the remote prompt's uuid while the bridge is on", async () => {
    // Arrange
    let uuid: string | undefined;

    // Act
    const result = resultDelivered();
    const driven = await driveScenario([], {
      onMessage: result.onMessage,
      during: async (query) => {
        await query.enableRemoteControl(true, "parser-fix");
        uuid = (query as FakeQuery).injectRemotePrompt("hello");
        await result.delivered;
      },
    });

    // Assert
    expect(theResult(driven).user_message_uuid).toBe(uuid);
  });

  it("files the remote prompt in the transcript as a person's, from the bridge", async () => {
    // Arrange, Act
    const result = resultDelivered();
    const driven = await driveScenario([], {
      onMessage: result.onMessage,
      during: async (query) => {
        await query.enableRemoteControl(true, "parser-fix");
        (query as FakeQuery).injectRemotePrompt("hello");
        await result.delivered;
      },
    });

    // Assert
    expect(recordsOfType(driven.transcript(), "user")[0]).toMatchObject({
      origin: { kind: "human" },
      promptSource: "bridge",
    });
  });
});
