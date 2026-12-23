/**
 * The real query's OPTIONS are the contract; the factory itself needs the live
 * SDK and is therefore unreachable from a hermetic suite (the vendor guard
 * throws). Every option asserted here is load-bearing per
 * docs/overhaul/shim.md.
 */
import { mkdtempSync, mkdirSync, writeFileSync, writeSync } from "node:fs";
import os from "node:os";
import path from "node:path";
import { afterEach, beforeAll, describe, expect, it, vi } from "vitest";
import { denyResult } from "../../src/engine/deny-result.js";
import { logRecordsSince } from "../log-records.js";
import { testTempDir } from "../temp-dir.js";
import {
  asQueryLike,
  boundSessionId,
  createRealInference,
  denyEveryTool,
  realInferenceOptions,
  realQueryOptions,
  vendorSpawner,
  type RealQuerySpec,
  type SpawnChild,
  type VendorChildExit,
} from "../../src/sdk/real-query.js";
import { LANDING_REL_PATHS, METAPROMPT_REL_PATH, DOOM_CHECKOUT_REL_PATH, readLandingSection, standingSection, workspaceSection } from "../../src/metaprompt.js";
import { zettelHooks } from "../../src/sdk/zettel-hooks.js";
import { VendorCallsForbiddenError } from "../../src/vendor-guard.js";

/** The servers argument of a test that is not about Zettel's own MCP server. */
const NO_SERVERS = {};

function homeWithMetaprompt(text: string): string {
  const home = mkdtempSync(path.join(os.tmpdir(), "shim-real-query-"));
  const file = path.join(home, DOOM_CHECKOUT_REL_PATH, METAPROMPT_REL_PATH);
  mkdirSync(path.dirname(file), { recursive: true });
  writeFileSync(file, text, "utf8");
  // Every landing's section beside it, as a doom checkout carries.
  for (const rel of Object.values(LANDING_REL_PATHS)) {
    writeFileSync(path.join(home, DOOM_CHECKOUT_REL_PATH, rel), `landing section ${rel}`, "utf8");
  }
  return home;
}

function spec(overrides: Partial<RealQuerySpec> = {}): RealQuerySpec {
  return {
    profile: { kind: "agent", standing: { kind: "linked_workspace" }, landing: "through_queue", tools: { chessBoard: false } },
    cwd: "/ws",
    workspaceName: "parser-fix",
    claudeConfigDir: "/accounts/primary",
    binding: { kind: "fresh", sessionId: "vendor-1" },
    permissionMode: "default",
    canUseTool: async () => denyResult("unused"),
    abortController: new AbortController(),
    autoCompaction: "on",
    home: mkdtempSync(path.join(os.tmpdir(), "shim-real-query-empty-")),
    ...overrides,
  };
}

describe("realQueryOptions", () => {
  it("hands the session Zettel's own MCP servers", () => {
    // Arrange.
    const servers = { "zettel": { type: "sdk", name: "zettel" } } as never;

    // Act.
    const options = realQueryOptions(spec(), servers);

    // Assert.
    expect(options.mcpServers).toBe(servers);
  });

  it("pre-allows Zettel's own board tool so it never raises a permission prompt", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.allowedTools).toEqual(["mcp__zettel__show_chess_board"]);
  });

  it("keeps the claude_code preset so the model can resolve ~, naming the workspace", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.systemPrompt).toEqual({
      type: "preset",
      preset: "claude_code",
      append: `${workspaceSection("parser-fix")}\n\n${standingSection({ kind: "linked_workspace" })}`,
    });
  });

  it("ends a lead's system prompt with the lead notice", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ profile: { kind: "agent", standing: { kind: "lead", space: "merge_queue" }, landing: "lead", tools: { chessBoard: false } } }), NO_SERVERS);

    // Assert.
    const append = (options.systemPrompt as { append?: string }).append ?? "";
    expect(append.endsWith(standingSection({ kind: "lead", space: "merge_queue" }))).toBe(true);
  });

  it.each([
    { name: "a session landing through the queue", landing: "through_queue" as const, settings: undefined },
    { name: "a lead", landing: "lead" as const, settings: undefined },
    { name: "a session holding the queue bypass mode", landing: "bypassing_queue" as const, settings: { skillOverrides: { "zettel-merge-queue": "off" } } },
  ])("starts $name with the vendor settings it needs", ({ landing, settings }) => {
    // Arrange, Act.
    const options = realQueryOptions(
      spec({ profile: { kind: "agent", standing: { kind: "lead", space: "repository" }, landing, tools: { chessBoard: false } } }),
      NO_SERVERS,
    );

    // Assert.
    expect(options.settings).toEqual(settings);
  });

  it("starts an agent session whose auto-compaction is off with the vendor's own compaction off", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ autoCompaction: "off" }), NO_SERVERS);

    // Assert.
    expect(options.settings).toEqual({ autoCompactEnabled: false });
  });

  it("starts a bypassing session whose auto-compaction is off with both settings", () => {
    // Arrange, Act.
    const options = realQueryOptions(
      spec({ autoCompaction: "off", profile: { kind: "agent", standing: { kind: "linked_workspace" }, landing: "bypassing_queue", tools: { chessBoard: false } } }),
      NO_SERVERS,
    );

    // Assert.
    expect(options.settings).toEqual({ skillOverrides: { "zettel-merge-queue": "off" }, autoCompactEnabled: false });
  });

  it("appends the canonical metaprompt to the preset", () => {
    // Arrange.
    const home = homeWithMetaprompt("BE EXCELLENT");

    // Act.
    const options = realQueryOptions(spec({ home }), NO_SERVERS);

    // Assert.
    expect(options.systemPrompt).toEqual({
      type: "preset",
      preset: "claude_code",
      append: `BE EXCELLENT\n\n${readLandingSection("through_queue", home)}\n\n${workspaceSection("parser-fix")}\n\n${standingSection({ kind: "linked_workspace" })}`,
    });
  });

  it("hooks the vendor's ListAgents and SendMessage so they point at Zettel's workspaces", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.hooks).toEqual(zettelHooks());
  });

  it("loads user, project and local settings so denied.by_policy exists", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.settingSources).toEqual(["user", "project", "local"]);
  });

  it("asks for partial messages so the fold has stream events", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.includePartialMessages).toBe(true);
  });

  it("asks for subagent text so a spawned agent is not a black box", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.forwardSubagentText).toBe(true);
  });

  it("asks for summarized adaptive thinking so thinking bubbles render", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.thinking).toEqual({ type: "adaptive", display: "summarized" });
  });

  it("PRE-MINTS the vendor session id on a fresh start", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ binding: { kind: "fresh", sessionId: "vendor-42" } }), NO_SERVERS);

    // Assert.
    expect(options).toMatchObject({ sessionId: "vendor-42" });
  });

  it("never carries a resume handle on a fresh start", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ binding: { kind: "fresh", sessionId: "vendor-42" } }), NO_SERVERS);

    // Assert.
    expect(options.resume).toBeUndefined();
  });

  it("resumes by vendor id and mints no session id of its own", () => {
    // Arrange, Act.
    const options = realQueryOptions(
      spec({ binding: { kind: "resume", resumeSessionId: "vendor-old" } }),
      NO_SERVERS,
    );

    // Assert.
    expect({ resume: options.resume, sessionId: options.sessionId }).toEqual({
      resume: "vendor-old",
      sessionId: undefined,
    });
  });

  it("makes the spawned account root authoritative in the child environment", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ claudeConfigDir: "/accounts/secondary" }), NO_SERVERS);

    // Assert.
    expect(options.env?.CLAUDE_CONFIG_DIR).toBe("/accounts/secondary");
  });

  it("turns the vendor's own API retries off, so Zettel owns the cadence", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.env?.CLAUDE_CODE_MAX_RETRIES).toBe("0");
  });

  it("asks the vendor to state its session state on the stream, which the stand-down guard reads", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.env?.CLAUDE_CODE_EMIT_SESSION_STATE_EVENTS).toBe("1");
  });

  it("passes the rest of the environment through to the child", () => {
    // Arrange.
    process.env.ZETTEL_REAL_QUERY_PROBE = "kept";

    // Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.env?.ZETTEL_REAL_QUERY_PROBE).toBe("kept");
    delete process.env.ZETTEL_REAL_QUERY_PROBE;
  });

  it("NEVER overrides the agent binary the SDK bundles (R12)", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.pathToClaudeCodeExecutable).toBeUndefined();
  });

  it("omits the model entirely when none was requested", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect("model" in options).toBe(false);
  });

  it("states the requested model when one was", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ model: "claude-opus-5" }), NO_SERVERS);

    // Assert.
    expect(options.model).toBe("claude-opus-5");
  });

  it("hands the query its cwd, permission mode, gate and abort controller", () => {
    // Arrange.
    const abortController = new AbortController();
    const canUseTool: RealQuerySpec["canUseTool"] = async () => denyResult("no");

    // Act.
    const options = realQueryOptions(
      spec({ cwd: "/ws/feature", permissionMode: "plan", canUseTool, abortController }),
      NO_SERVERS,
    );

    // Assert.
    expect({
      cwd: options.cwd,
      permissionMode: options.permissionMode,
      canUseTool: options.canUseTool,
      abortController: options.abortController,
    }).toEqual({
      cwd: "/ws/feature",
      permissionMode: "plan",
      canUseTool,
      abortController,
    });
  });
});

describe("realQueryOptions for a chat session", () => {
  const chat = (): RealQuerySpec => spec({ profile: { kind: "chat", systemPrompt: "Answer questions clearly." } });

  it("answers under the daemon's system prompt verbatim, not the coding preset", () => {
    // Arrange, Act.
    const options = realQueryOptions(chat(), {});

    // Assert.
    expect(options.systemPrompt).toEqual({ type: "custom", prompt: "Answer questions clearly." });
  });

  it("states no vendor settings for a chat whose auto-compaction is on", () => {
    // Arrange, Act.
    const options = realQueryOptions(chat(), {});

    // Assert.
    expect(options).not.toHaveProperty("settings");
  });

  it("starts a chat whose auto-compaction is off with the vendor's own compaction off", () => {
    // Arrange, Act.
    const options = realQueryOptions({ ...chat(), autoCompaction: "off" }, {});

    // Assert.
    expect(options.settings).toEqual({ autoCompactEnabled: false });
  });

  it("loads no filesystem settings, so no skills, CLAUDE.md or memory reach a chat", () => {
    // Arrange, Act.
    const options = realQueryOptions(chat(), {});

    // Assert.
    expect(options.settingSources).toEqual([]);
  });

  it("gives a chat no tools, no pre-allowed tools and no MCP servers", () => {
    // Arrange.
    const servers = { "zettel": { type: "sdk", name: "zettel" } } as never;

    // Act.
    const options = realQueryOptions(chat(), servers);

    // Assert.
    expect(options.tools).toEqual([]);
    expect(options.allowedTools).toEqual([]);
    expect(options.mcpServers).toEqual({});
  });

  it("gives a chat no hooks, since it has no tools to hook", () => {
    // Arrange, Act.
    const options = realQueryOptions(chat(), NO_SERVERS);

    // Assert.
    expect(options.hooks).toEqual({});
  });

  it("keeps everything the profile does not decide, such as the cwd and partial messages", () => {
    // Arrange, Act.
    const options = realQueryOptions(chat(), {});

    // Assert.
    expect(options.cwd).toBe("/ws");
    expect(options.includePartialMessages).toBe(true);
  });
});

describe("realQueryOptions on a resume", () => {
  it("carries the rewind target alongside the resume handle", () => {
    // Arrange, Act — the keep-alive rewind is a vendor option, not a shim
    // intention: it has to reach the SDK to have happened at all.
    const options = realQueryOptions(
      spec({
        binding: { kind: "resume", resumeSessionId: "vendor-old" },
        resumeSessionAt: "msg-uuid-7",
      }),
      NO_SERVERS,
    );

    // Assert.
    expect({ resume: options.resume, resumeSessionAt: options.resumeSessionAt }).toEqual({
      resume: "vendor-old",
      resumeSessionAt: "msg-uuid-7",
    });
  });

  it("carries the dropped turn's prompt uuid beside the rewind target", () => {
    // Arrange, Act — RollBackSession's single-turn guard is a vendor option too.
    const options = realQueryOptions(
      spec({
        binding: { kind: "resume", resumeSessionId: "vendor-old" },
        resumeSessionAt: "msg-uuid-7",
        resumeDropsTurn: "prompt-uuid-8",
      }),
      NO_SERVERS,
    );

    // Assert.
    expect(options.resumeDropsTurn).toBe("prompt-uuid-8");
  });

  it("omits the dropped turn when the resume named none", () => {
    // Arrange, Act.
    const options = realQueryOptions(
      spec({ binding: { kind: "resume", resumeSessionId: "vendor-old" }, resumeSessionAt: "msg-uuid-7" }),
      NO_SERVERS,
    );

    // Assert.
    expect(options).not.toHaveProperty("resumeDropsTurn");
  });

  it("omits the rewind target when the resume named none", () => {
    // Arrange, Act.
    const options = realQueryOptions(
      spec({ binding: { kind: "resume", resumeSessionId: "vendor-old" } }),
      NO_SERVERS,
    );

    // Assert.
    expect(options.resumeSessionAt).toBeUndefined();
  });
});

/**
 * The per-task stop declaration. Without it the CLI fails closed and an
 * interrupt kills every background agent, so it must ride EVERY way a session
 * comes into being: a fresh start, a resume (a relaunch is a resume on a new
 * shim), and a rewound resume.
 */
describe("realQueryOptions declares the per-task stop", () => {
  it.each([
    { name: "a fresh start", overrides: { binding: { kind: "fresh", sessionId: "vendor-1" } } },
    { name: "a resume", overrides: { binding: { kind: "resume", resumeSessionId: "vendor-old" } } },
    {
      name: "a rewound resume",
      overrides: { binding: { kind: "resume", resumeSessionId: "vendor-old" }, resumeSessionAt: "msg-uuid-7" },
    },
  ] satisfies { name: string; overrides: Partial<RealQuerySpec> }[])("on $name", ({ overrides }) => {
    // Arrange, Act.
    const options = realQueryOptions(spec(overrides), NO_SERVERS);

    // Assert.
    expect(options.perTaskStopAffordance).toBe(true);
  });
});

/**
 * The user-message echoes (`--replay-user-messages`): asked for by a session's
 * own query, so a Remote Control prompt typed on claude.ai is seen at all, and
 * by nothing else.
 */
describe("realQueryOptions asks for user-message echoes", () => {
  it("passes the bare --replay-user-messages flag when the spec asks for echoes", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ replayUserMessages: true }), NO_SERVERS);

    // Assert.
    expect(options.extraArgs).toEqual({ "replay-user-messages": null, chrome: null });
  });

  it("passes no echo flag when the spec does not ask for echoes", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.extraArgs).not.toHaveProperty("replay-user-messages");
  });
});

/** Claude in Chrome (`--chrome`): on for agent sessions only. */
describe("realQueryOptions enables Claude in Chrome", () => {
  it("passes the bare --chrome flag for an agent session", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec(), NO_SERVERS);

    // Assert.
    expect(options.extraArgs).toEqual({ chrome: null });
  });

  it("merges with the echo flag for an agent session that asks for echoes", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ replayUserMessages: true }), NO_SERVERS);

    // Assert.
    expect(options.extraArgs).toEqual({ "replay-user-messages": null, chrome: null });
  });

  it("passes no --chrome flag for a chat session", () => {
    // Arrange, Act.
    const options = realQueryOptions(
      spec({ profile: { kind: "chat", systemPrompt: "Answer." } }),
      NO_SERVERS,
    );

    // Assert.
    expect(options.extraArgs).toBeUndefined();
  });

  it("passes only the echo flag for a chat session that asks for echoes", () => {
    // Arrange, Act.
    const options = realQueryOptions(
      spec({ replayUserMessages: true, profile: { kind: "chat", systemPrompt: "Answer." } }),
      NO_SERVERS,
    );

    // Assert.
    expect(options.extraArgs).toEqual({ "replay-user-messages": null });
  });
});

/**
 * File checkpointing. RollBackSession's `restore_files` rewinds the files to a
 * prompt, which only works for a prompt sent with checkpointing on, so it rides
 * every way a session comes into being.
 */
describe("realQueryOptions turns file checkpointing on", () => {
  it.each([
    { name: "a fresh start", overrides: { binding: { kind: "fresh", sessionId: "vendor-1" } } },
    { name: "a resume", overrides: { binding: { kind: "resume", resumeSessionId: "vendor-old" } } },
    {
      name: "a rewound resume",
      overrides: { binding: { kind: "resume", resumeSessionId: "vendor-old" }, resumeSessionAt: "msg-uuid-7" },
    },
  ] satisfies { name: string; overrides: Partial<RealQuerySpec> }[])("on $name", ({ overrides }) => {
    // Arrange, Act.
    const options = realQueryOptions(spec(overrides), NO_SERVERS);

    // Assert.
    expect(options.enableFileCheckpointing).toBe(true);
  });
});

/**
 * The factory itself. It routes through the vendor guard, which is the ONE
 * place the SDK can enter this process; the suite mocks that chokepoint so the
 * vendor is never reached and the options the factory hands over are visible.
 */
describe("createRealQuery", () => {
  afterEach(() => {
    vi.doUnmock("../../src/vendor-guard.js");
    vi.resetModules();
  });

  /** The mocked chokepoint, plus the arguments the factory hands the SDK. */
  async function withMockedSdk(): Promise<{
    createRealQuery: typeof import("../../src/sdk/real-query.js").createRealQuery;
    calls: Array<{ prompt: unknown; options: Record<string, unknown> }>;
    sites: string[];
    query: unknown;
  }> {
    const calls: Array<{ prompt: unknown; options: Record<string, unknown> }> = [];
    const sites: string[] = [];
    // The runtime query's undeclared getSettings is part of what the SDK
    // hands back (see asQueryLike), so the stand-in carries it too.
    const query = {
      interrupt: async (): Promise<void> => {},
      getSettings: () => Promise.resolve({ applied: { effort: null } }),
      cancelAsyncMessage: () => Promise.resolve(false),
      enableRemoteControl: () => Promise.resolve({}),
    };
    vi.resetModules();
    vi.doMock("../../src/vendor-guard.js", () => ({
      importRealSDK: (site: string) => {
        sites.push(site);
        return Promise.resolve({
          query: (args: { prompt: unknown; options: Record<string, unknown> }) => {
            calls.push(args);
            return query;
          },
          createSdkMcpServer: (options: { name: string }) => ({ type: "sdk", name: options.name }),
          tool: (name: string) => ({ name }),
        });
      },
    }));
    const log = await import("../../src/log.js");
    log.configureLog({ fd: 3, warningsFd: 6, cwd: "/ws", workspaceId: "00000000000000ff", zettelSessionId: "real-query-suite" });
    const mod = await import("../../src/sdk/real-query.js");
    return { createRealQuery: mod.createRealQuery, calls, sites, query };
  }

  it("names its own call site at the vendor chokepoint", async () => {
    // Arrange.
    const { createRealQuery, sites } = await withMockedSdk();

    // Act.
    await createRealQuery(spec(), (async function* () {})());

    // Assert — a blocked call has to say WHICH vendor entry was tripped.
    expect(sites).toEqual(["createRealQuery"]);
  });

  it("hands the SDK the prompt stream and the assembled options", async () => {
    // Arrange.
    const { createRealQuery, calls } = await withMockedSdk();
    const prompt = (async function* () {})();

    // Act.
    await createRealQuery(spec({ binding: { kind: "fresh", sessionId: "vendor-9" } }), prompt);

    // Assert.
    expect(calls).toHaveLength(1);
    expect(calls[0].prompt).toBe(prompt);
    expect(calls[0].options).toMatchObject({ sessionId: "vendor-9", includePartialMessages: true });
  });

  it("names the RESUMED vendor session in the construction record", async () => {
    // Arrange: a resume binding carries its id under a different field than a
    // fresh one, and the record has to name whichever one applies.
    const { createRealQuery } = await withMockedSdk();
    vi.mocked(writeSync).mockClear();

    // Act.
    await createRealQuery(
      spec({ binding: { kind: "resume", resumeSessionId: "vendor-resumed-7" } }),
      (async function* () {})(),
    );

    // Assert.
    const records = logRecordsSince(0)
      .filter((record) => record.message === "constructing the real vendor query");
    expect(records.map((record) => record.context.vendor_session_id)).toEqual(["vendor-resumed-7"]);
  });

  it("hands the live query Zettel's own MCP server, built from the live SDK, when the profile offers its tool", async () => {
    // Arrange.
    const { createRealQuery, calls } = await withMockedSdk();
    const offering = spec({ profile: { kind: "agent", standing: { kind: "linked_workspace" }, landing: "through_queue", tools: { chessBoard: true } } });

    // Act.
    await createRealQuery(offering, (async function* () {})());

    // Assert.
    expect(calls[0]?.options.mcpServers).toEqual({ "zettel": { type: "sdk", name: "zettel" } });
  });

  it("hands the live query no zettel MCP server when the profile offers no tool", async () => {
    // Arrange.
    const { createRealQuery, calls } = await withMockedSdk();

    // Act.
    await createRealQuery(spec(), (async function* () {})());

    // Assert.
    expect(calls[0]?.options.mcpServers).toEqual({});
  });

  it("returns the SDK's own query object rather than a wrapper", async () => {
    // Arrange.
    const { createRealQuery, query } = await withMockedSdk();

    // Act.
    const created = await createRealQuery(spec(), (async function* () {})());

    // Assert.
    expect(created).toBe(query);
  });
});

// ---------------------------------------------------------------------------
// the spawner that watches the child end
// ---------------------------------------------------------------------------

/**
 * A child that spawns nothing.
 *
 * IT IS A FAKE AND NOT A REAL PROCESS ON PURPOSE: this suite tests what the
 * spawner DOES with a child, and spawning a real one to learn that would make
 * a unit test wait on the operating system.
 */
class FakeChild {
  /** Absent until set: a child with no pid is one that never spawned. */
  pid: number | undefined;
  readonly exitListeners: ((code: number | null, signal: NodeJS.Signals | null) => void)[] = [];
  readonly errorListeners: ((err: Error) => void)[] = [];
  readonly stderrListeners: ((chunk: string) => void)[] = [];
  encoding = "";
  readonly stderr = {
    setEncoding: (encoding: string): void => {
      this.encoding = encoding;
    },
    on: (_event: string, listener: (chunk: string) => void): void => {
      this.stderrListeners.push(listener);
    },
  };
  once(event: string, listener: (...args: never[]) => void): void {
    if (event === "exit") this.exitListeners.push(listener as (code: number | null, signal: NodeJS.Signals | null) => void);
    if (event === "error") this.errorListeners.push(listener as (err: Error) => void);
  }
  exit(code: number | null, signal: NodeJS.Signals | null): void {
    for (const listener of this.exitListeners) listener(code, signal);
  }
  fail(err: Error): void {
    for (const listener of this.errorListeners) listener(err);
  }
  say(chunk: string): void {
    for (const listener of this.stderrListeners) listener(chunk);
  }
}

function spawnOptions(): Parameters<SpawnChild>[0] {
  return {
    command: "claude",
    args: ["--print"],
    cwd: "/ws",
    env: {},
    signal: new AbortController().signal,
  };
}

describe("the vendor spawner", () => {
  it("reports the child's exit code", () => {
    // Arrange.
    const child = new FakeChild();
    const seen: VendorChildExit[] = [];
    const spawner = vendorSpawner({ onChildExit: (exit) => seen.push(exit) }, () => child as never);

    // Act.
    spawner(spawnOptions());
    child.exit(137, null);

    // Assert.
    expect(seen).toEqual([{ code: 137, signal: null }]);
  });

  it("reports the spawn of a child that ran", () => {
    // Arrange.
    const child = new FakeChild();
    child.pid = 4242;
    let spawns = 0;
    const spawner = vendorSpawner({ onChildExit: () => undefined, onChildSpawn: () => (spawns += 1) }, () => child as never);

    // Act.
    spawner(spawnOptions());

    // Assert.
    expect(spawns).toBe(1);
  });

  it("reports no spawn for a child whose spawn failed", () => {
    // Arrange.
    const child = new FakeChild();
    let spawns = 0;
    const spawner = vendorSpawner({ onChildExit: () => undefined, onChildSpawn: () => (spawns += 1) }, () => child as never);

    // Act.
    spawner(spawnOptions());
    child.fail(Object.assign(new Error("spawn claude ENOENT"), { code: "ENOENT" }));

    // Assert.
    expect(spawns).toBe(0);
  });

  it("reports the signal that killed the child", () => {
    // Arrange.
    const child = new FakeChild();
    const seen: VendorChildExit[] = [];
    const spawner = vendorSpawner({ onChildExit: (exit) => seen.push(exit) }, () => child as never);

    // Act.
    spawner(spawnOptions());
    child.exit(null, "SIGKILL");

    // Assert.
    expect(seen).toEqual([{ code: null, signal: "SIGKILL" }]);
  });

  it("reports the structured errno of a spawn that failed", () => {
    // Arrange.
    const child = new FakeChild();
    const seen: VendorChildExit[] = [];
    const spawner = vendorSpawner({ onChildExit: (exit) => seen.push(exit) }, () => child as never);
    const err = Object.assign(new Error("spawn claude ENOENT"), { code: "ENOENT" });

    // Act.
    spawner(spawnOptions());
    child.fail(err);

    // Assert.
    expect(seen).toEqual([{ code: null, signal: null, spawnErrno: "ENOENT" }]);
  });

  it("reports an empty errno for a spawn failure that states no code", () => {
    // Arrange.
    const child = new FakeChild();
    const seen: VendorChildExit[] = [];
    const spawner = vendorSpawner({ onChildExit: (exit) => seen.push(exit) }, () => child as never);

    // Act.
    spawner(spawnOptions());
    child.fail(new Error("spawn failed"));

    // Assert.
    expect(seen).toEqual([{ code: null, signal: null, spawnErrno: "" }]);
  });

  it("leaves an error from a child that DID spawn to the SDK", () => {
    // Arrange.
    const child = new FakeChild();
    child.pid = 4242;
    const seen: VendorChildExit[] = [];
    const spawner = vendorSpawner({ onChildExit: (exit) => seen.push(exit) }, () => child as never);

    // Act.
    spawner(spawnOptions());
    child.fail(Object.assign(new Error("kill EPERM"), { code: "EPERM" }));

    // Assert.
    expect(seen).toEqual([]);
  });

  it("reports one end for a child whose failed spawn is followed by an exit", () => {
    // Arrange.
    const child = new FakeChild();
    const seen: VendorChildExit[] = [];
    const spawner = vendorSpawner({ onChildExit: (exit) => seen.push(exit) }, () => child as never);

    // Act.
    spawner(spawnOptions());
    child.fail(Object.assign(new Error("spawn claude EACCES"), { code: "EACCES" }));
    child.exit(-2, null);

    // Assert.
    expect(seen).toEqual([{ code: null, signal: null, spawnErrno: "EACCES" }]);
  });

  it("keeps feeding the stderr callback the SDK would otherwise feed", () => {
    // THE REGRESSION THIS EXISTS TO PREVENT. `SpawnedProcess` declares no
    // stderr, so a custom spawner is exactly where `Options.stderr` stops
    // being fed -- and the vendor's own refusals are printed there and
    // nowhere else.
    // Arrange.
    const child = new FakeChild();
    const said: string[] = [];
    const spawner = vendorSpawner({ onChildExit: () => undefined, onStderr: (chunk) => said.push(chunk) }, () => child as never);

    // Act.
    spawner(spawnOptions());
    child.say("No conversation found with session ID x");

    // Assert.
    expect(said).toEqual(["No conversation found with session ID x"]);
  });

  it("reads the child's stderr as text", () => {
    // Arrange.
    const child = new FakeChild();
    const spawner = vendorSpawner({ onChildExit: () => undefined, onStderr: () => undefined }, () => child as never);

    // Act.
    spawner(spawnOptions());

    // Assert.
    expect(child.encoding).toBe("utf8");
  });

  it("hands the SDK the child it spawned", () => {
    // Arrange.
    const child = new FakeChild();
    const spawner = vendorSpawner({ onChildExit: () => undefined }, () => child as never);

    // Act.
    const spawned = spawner(spawnOptions());

    // Assert.
    expect(spawned).toBe(child as never);
  });
});

describe("the options' choice between the stderr callback and the spawner", () => {
  it("installs the spawner when the caller wants the child's exit", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ onChildExit: () => undefined }), NO_SERVERS);

    // Assert.
    expect(typeof options.spawnClaudeCodeProcess).toBe("function");
  });

  it("leaves the SDK's own spawn alone when the caller does not", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ onStderr: () => undefined }), NO_SERVERS);

    // Assert.
    expect(options.spawnClaudeCodeProcess).toBeUndefined();
  });

  it("hands the caller a child held outside the shim when it asks for one", () => {
    // Arrange: a command that cannot run, so no holder is spawned.
    const held: unknown[] = [];
    const options = realQueryOptions(
      spec({ onChildExit: () => undefined, heldChild: { source: { kind: "spawn", place: { dir: testTempDir("held-"), workspace: "w" }, record: () => undefined }, onHeld: (child) => held.push(child) } }),
      NO_SERVERS,
    );

    // Act.
    const child = options.spawnClaudeCodeProcess?.({ command: "/nowhere/claude", args: [], env: {}, signal: new AbortController().signal });
    child?.on("error", () => undefined);

    // Assert.
    expect(held).toEqual([child]);
  });

  it("never sets both the stderr callback and the spawner", () => {
    // NEVER BOTH, or the same chunk is reported twice: the spawner takes the
    // callback over rather than running beside it.
    // Arrange, Act.
    const options = realQueryOptions(
      spec({ onStderr: () => undefined, onChildExit: () => undefined }),
      NO_SERVERS,
    );

    // Assert.
    expect(options.stderr).toBeUndefined();
  });

  it("keeps the stderr callback when there is no spawner to carry it", () => {
    // Arrange.
    const said: string[] = [];

    // Act.
    const options = realQueryOptions(spec({ onStderr: (chunk) => said.push(chunk) }), NO_SERVERS);
    options.stderr?.("boom");

    // Assert.
    expect(said).toEqual(["boom"]);
  });
});

describe("asQueryLike", () => {
  // The shim's logger is configured once per process, so once for the suite.
  beforeAll(async () => {
    const log = await import("../../src/log.js");
    log.configureLog({ fd: 3, warningsFd: 6, cwd: "/ws", workspaceId: "00000000000000ff", zettelSessionId: "real-query-suite" });
  });

  const COMPLETE = {
    getSettings: () => Promise.resolve({ applied: { effort: null } }),
    cancelAsyncMessage: () => Promise.resolve(false),
    enableRemoteControl: () => Promise.resolve({}),
  };

  it("passes a query that provides every undeclared member through unchanged", () => {
    // Arrange
    const query = { ...COMPLETE };
    // Act / Assert
    expect(asQueryLike(query)).toBe(query);
  });

  for (const member of ["getSettings", "cancelAsyncMessage", "enableRemoteControl"] as const) {
    it(`refuses a query that lost ${member}, loudly at construction`, () => {
      // Arrange
      const query: Record<string, unknown> = { ...COMPLETE };
      delete query[member];
      // Act / Assert
      expect(() => asQueryLike(query)).toThrow(new RegExp(`no longer provides ${member}`));
    });

    it(`records the refusal of a query that lost ${member} at error with its cause`, () => {
      // Arrange
      vi.mocked(writeSync).mockClear();
      const query: Record<string, unknown> = { ...COMPLETE };
      delete query[member];
      // Act
      expect(() => asQueryLike(query)).toThrow();
      // Assert
      const record = logRecordsSince(0).find((candidate) => candidate.message.includes(`provides no ${member}`));
      expect([record?.level, record?.context.cause]).toEqual(["error", `the vendor query's ${member} is not a function`]);
    });
  }
});

describe("realQueryOptions on an ephemeral fork", () => {
  it("resumes the parent, forks it and persists nothing, all three together", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ binding: { kind: "ephemeral_fork", parentSessionId: "vendor-parent" } }), NO_SERVERS);

    // Assert.
    expect({ resume: options.resume, forkSession: options.forkSession, persistSession: options.persistSession }).toEqual({
      resume: "vendor-parent",
      forkSession: true,
      persistSession: false,
    });
  });

  it("mints no session id of its own", () => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ binding: { kind: "ephemeral_fork", parentSessionId: "vendor-parent" } }), NO_SERVERS);

    // Assert.
    expect(options.sessionId).toBeUndefined();
  });

  it("carries the cut the fork ends at", () => {
    // Arrange, Act.
    const options = realQueryOptions(
      spec({ binding: { kind: "ephemeral_fork", parentSessionId: "vendor-parent" }, resumeSessionAt: "record-9" }),
      NO_SERVERS,
    );

    // Assert.
    expect(options.resumeSessionAt).toBe("record-9");
  });

  it.each([
    [{ kind: "fresh", sessionId: "vendor-42" }, "vendor-42"],
    [{ kind: "resume", resumeSessionId: "vendor-old" }, "vendor-old"],
    [{ kind: "ephemeral_fork", parentSessionId: "vendor-parent" }, "vendor-parent"],
  ] as const)("names the session %o binds to", (binding, named) => {
    // Arrange, Act, Assert.
    expect(boundSessionId(binding)).toBe(named);
  });
});

describe("realQueryOptions on a resume or a fresh start", () => {
  it.each([
    { kind: "fresh", sessionId: "vendor-42" },
    { kind: "resume", resumeSessionId: "vendor-old" },
  ] as const)("never forks or skips persisting on %o", (binding) => {
    // Arrange, Act.
    const options = realQueryOptions(spec({ binding }), NO_SERVERS);

    // Assert.
    expect({ forkSession: options.forkSession, persistSession: options.persistSession }).toEqual({
      forkSession: undefined,
      persistSession: undefined,
    });
  });
});

describe("realInferenceOptions: the headless inference call", () => {
  /** The options for a call on MODEL (none when absent). */
  const optionsFor = (model?: string): Record<string, unknown> =>
    realInferenceOptions({
      cwd: "/ws",
      claudeConfigDir: "/accounts/primary",
      abortController: new AbortController(),
      ...(model === undefined ? {} : { model }),
    });

  it.each([
    ["takes no tools", "tools", []],
    ["pre-allows no tools", "allowedTools", []],
    ["carries no agent system prompt", "systemPrompt", ""],
    ["persists no session", "persistSession", false],
    ["loads none of the user's settings", "settingSources", []],
    ["starts no MCP server", "mcpServers", {}],
    ["refuses every MCP server it was not handed", "strictMcpConfig", true],
    ["runs no hooks", "hooks", {}],
    ["thinks not at all", "thinking", { type: "disabled" }],
    ["answers in one turn", "maxTurns", 1],
    ["runs in the directory it was handed", "cwd", "/ws"],
  ] as const)("%s", (_case, option, value) => {
    expect(optionsFor()[option]).toEqual(value);
  });

  it.each(["resume", "sessionId", "forkSession", "resumeSessionAt", "continue"])("names no session (%s)", (option) => {
    expect(option in optionsFor()).toBe(false);
  });

  it("bills through the account root it was handed, with no vendor retry of its own", () => {
    const env = optionsFor()["env"] as Record<string, string>;

    expect([env["CLAUDE_CONFIG_DIR"], env["CLAUDE_CODE_MAX_RETRIES"]]).toEqual(["/accounts/primary", "0"]);
  });

  it("answers on the model it was handed", () => {
    expect(optionsFor("claude-haiku-5-5")["model"]).toBe("claude-haiku-5-5");
  });

  it("names no model when none was handed, leaving the account default", () => {
    expect("model" in optionsFor()).toBe(false);
  });

  it("refuses every tool that reaches its gate", async () => {
    const canUseTool = optionsFor()["canUseTool"] as (name: string, input: unknown) => Promise<{ behavior: string }>;

    expect((await canUseTool("Bash", {})).behavior).toBe("deny");
  });
});

describe("createRealInference", () => {
  it("refuses with the guard's own error naming createRealInference", async () => {
    // Arrange: ZETTEL_FORBID_VENDOR_CALLS=1 is set for every test run.
    let raised: unknown;

    // Act.
    try {
      await createRealInference(
        { cwd: "/ws", claudeConfigDir: "/accounts/primary", abortController: new AbortController() },
        (async function* () {})(),
      );
    } catch (err) {
      raised = err;
    }

    // Assert.
    expect({
      typed: raised instanceof VendorCallsForbiddenError,
      site: raised instanceof Error && /blocked at: createRealInference/.test(raised.message),
    }).toEqual({ typed: true, site: true });
  });
});

describe("denyEveryTool", () => {
  it("refuses whatever tool reaches it", async () => {
    expect(await denyEveryTool("Bash", {}, {} as never)).toEqual({
      behavior: "deny",
      message: "a headless inference call takes no tools",
    });
  });

  it("is the gate the real inference call is built with", () => {
    expect(realInferenceOptions({ cwd: "/ws", claudeConfigDir: "/a", abortController: new AbortController() }).canUseTool).toBe(
      denyEveryTool,
    );
  });
});

describe("realQueryOptions for a query that takes no tools", () => {
  it("adds a PreToolUse hook beside Zettel's own", () => {
    // Arrange, Act
    const plain = realQueryOptions(spec(), {});
    const refusing = realQueryOptions(spec({ refuseTools: "takes no tools" }), {});

    // Assert
    expect(refusing.hooks?.PreToolUse).toHaveLength((plain.hooks?.PreToolUse?.length ?? 0) + 1);
  });

  it("changes nothing else the request carries", () => {
    // Arrange
    const shared = spec();

    // Act
    const { hooks: _plain, env: _plainEnv, ...plain } = realQueryOptions(shared, {});
    const { hooks: _refusing, env: _refusingEnv, ...refusing } = realQueryOptions({ ...shared, refuseTools: "no" }, {});

    // Assert
    expect(refusing).toEqual(plain);
  });
});
