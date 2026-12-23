/**
 * The session engine, end to end over a scripted vendor.
 *
 * WHAT THIS GUARDS: the acts that are irreversible or invisible. A cold resume
 * is REFUSED with its cost before a token is spent; the session lock is taken
 * BEFORE the SDK is touched, so two shims can never write one transcript; the
 * teardown resolves every pending callback as denied before anything else,
 * because an unresolved `canUseTool` wedges the vendor process outright.
 */
import { NESTED_SPAWN_RECORD_BOUND_MS, NESTED_SPAWN_RECORD_MEASURED_MS } from "../../src/store/locator.js";
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { nextPush } from "../next-push.js";
import { testTempDir } from "../temp-dir.js";
import path from "node:path";
import { beforeEach, describe, expect, it, onTestFinished, vi } from "vitest";
import { logRecordsDuring, logRecordsSince, logSinkMark, untilLogged } from "../log-records.js";
import { holds, untilPushed } from "../until-pushed.js";
import { create } from "@bufbuild/protobuf";
import { Code } from "@connectrpc/connect";
import { conversationv1, shimv1, storev1 } from "../../src/proto.js";
import { recordAgentBinaryVersion, resetAgentBinaryVersionForTest } from "../../src/build-identity.js";
import { CACHE_TTL_1H_MS, CACHE_TTL_5M_MS } from "../../src/engine/cold.js";
import { bindLog, clearRequestId } from "../../src/log.js";
import {
  createEngine,
  INIT_TIMEOUT_MS,
  LIVE_SIGNAL_TIMEOUT_MS,
  liveSignalBound,
  type InferenceSpec,
  type QuerySpec,
  type SessionEngine,
  type SessionLeft,
} from "../../src/engine/session.js";
import { BARRIER_TYPE } from "../../src/sdk/held-child.js";
import { heldChildFile } from "../../src/engine/carry.js";
import { ScriptedHeldChild } from "./scripted-held-child.js";
import { contextCutUpsertKey } from "../../src/store/keys.js";
import { compactionPrompt } from "../../src/engine/compaction.js";
import { SUMMARY_PART_CHARS } from "../../src/engine/conversation-text.js";
import { agentIdPath } from "../../src/engine/identity.js";
import { settleable } from "../../src/engine/settleable.js";
import { backupPath } from "../../src/engine/backup.js";
import { LockHeldError, LockHolderUnavailableError, workspaceLockKey, type LockRelease } from "../../src/locks.js";
import { textSaid } from "../../src/engine/turn.js";
import { saidContent } from "../../src/engine/said-content.js";
import { KEEPALIVE_PROMPT_MARKER } from "../../src/engine/keepalive.js";
import { toStanding } from "../../src/engine/permission-gate.js";
import { UNSTATED_SUBAGENT_TYPE } from "../../src/engine/vendor-spend.js";
import { sessionFault } from "../../src/service/failures.js";
import { SYNTHETIC_MODEL } from "../../src/model.js";
import type {
  ContextUsageLike,
  PlanUsageLike,
  McpServerStatusLike,
  ModelInfoLike,
  SlashCommandLike,
} from "../../src/sdk/types.js";
import { mainAgentId, promptVendorUuid } from "../../src/convert/ids.js";
// STATICALLY, NOT `await import(...)` AT THE CALL SITE: the engine recognizes
// a store outage by `instanceof PersistenceError`, so a copy of the class
// from a second module graph would sail past every one of those arms. The
// static binding is the file's one copy and cannot drift from the engine's.
import { PersistenceError, type PersistEntry } from "../../src/store/persistence.js";
import type { SdkMessage, SdkUserMessage } from "../../src/sdk/types.js";
import {
  NETWORK_RESUME_PROBE_INTERVAL_MS,
} from "../../src/engine/network-resume.js";
import { isNetworkResumePrompt, resumePromptTargets } from "../../src/engine/network-resume-prompt.js";
import { NETWORK_RESUME_SOURCE, VENDOR_ERROR_RETRY_SOURCE } from "../../src/engine/shim-prompt.js";
import { VENDOR_ERROR_RETRY_INTERVAL_MS } from "../../src/engine/vendor-error-retry.js";
import { isVendorErrorRetryPrompt } from "../../src/engine/vendor-error-retry-prompt.js";
import { rollBackSessionRequestFor } from "../service/requests.js";
import type { ForkVendorSession } from "../../src/engine/fork-session.js";
import { ManualScheduler, RecordingFold, RecordingPersistence, ScriptedProbe, ownedBy, ownedBySession, ScriptedQuery, emitSummary, errorResultMessage, hookResponse, initMessage, resultMessage, unexpectedInference, unexpectedVendorFork } from "./fakes.js";
import { DENIED_WITHOUT_REASON } from "../../src/engine/deny-result.js";
import { projectDir, transcriptPath } from "../../src/engine/vendor-paths.js";
import { FakeSkillWatchFs } from "./skill-watch-fake.js";
import type { SkillWatchFs } from "../../src/engine/skill-watch.js";
import { agentProfile } from "../service/requests.js";

/** Where a held child would be; the scripted one is nowhere. */
const HELD_AT = { dir: "/nowhere/vendor", workspace: "aaaa000011112222" };

interface Harness {
  readonly engine: SessionEngine;
  readonly persistence: RecordingPersistence;
  readonly fold: RecordingFold;
  readonly scheduler: ManualScheduler;
  /** The network-resume loop's own scheduler, fired by hand. */
  readonly networkScheduler: ManualScheduler;
  /** The vendor-error retry's own scheduler, fired by hand. */
  readonly retryScheduler: ManualScheduler;
  /** The reachability probe the network-resume loop asks. */
  readonly probe: ScriptedProbe;
  readonly queries: { spec: QuerySpec; query: ScriptedQuery }[];
  /** Every headless inference call the summarizer made, in order. */
  readonly inferences: { spec: InferenceSpec; query: ScriptedQuery }[];
  readonly stateDir: string;
  readonly configDir: string;
  readonly cwd: string;
  readonly locks: string[];
  /** Every workspace directory the engine claimed a kernel lock on. */
  readonly workspaceLocks: string[];
  readonly released: string[];
  /** Every exit code the engine asked `main.ts` to end the process with. */
  readonly exits: number[];
  /** How the session left at each of those exits, as the engine told `main.ts`. */
  readonly left: (SessionLeft | undefined)[];
  /** The held child each query was given, in order, under `holdVendorChild`. */
  readonly children: ScriptedHeldChild[];
  /**
   * Every client uuid the engine sent under, in order: the keep-alive's minted
   * ones and every other send's derived prompt uuid. A scripted reply stamps
   * the latest to answer that send, as the vendor does.
   */
  readonly minted: string[];
}

function scratch(): string {
  return testTempDir("shim-session-");
}

/** Write a transcript for `sessionId` where the vendor would have written it. */
function writeTranscript(configDir: string, cwd: string, sessionId: string, lines: unknown[]): void {
  const dir = projectDir(configDir, cwd);
  mkdirSync(dir, { recursive: true });
  writeFileSync(
    path.join(dir, `${sessionId}.jsonl`),
    `${lines.map((line) => JSON.stringify(line)).join("\n")}\n`,
    "utf8",
  );
}

/** The record a reasonless denial used to leave: an errored result with no content. */
function emptyErrorResultLine(): Record<string, unknown> {
  return {
    type: "user",
    uuid: "u-denied",
    parentUuid: "u-1",
    message: { role: "user", content: [{ type: "tool_result", tool_use_id: "toolu_1", is_error: true, content: "" }] },
  };
}

/** The context this fixture reports, ABOVE the cold gate's 150,000-token floor. */
const FIXTURE_CONTEXT_TOKENS = 180_000;

/**
 * One assistant line, reporting a context the cold gate WILL ask about.
 *
 * The floor (owner ruling, `engine/cold.ts`) means a fixture at or under
 * 150,000 tokens resumes warm no matter how long the lapse, so a cold-gate test built
 * on one would pass for the wrong reason. `smallAssistantLine` is the
 * deliberately-under-the-floor counterpart.
 */
function assistantLine(overrides: Record<string, unknown> = {}): Record<string, unknown> {
  return {
    type: "assistant",
    uuid: "u-1",
    // THE CONVERSATION'S FIRST RECORD names a null parent, as the vendor
    // writes it: a record naming none never joins the chain (joinsChain).
    parentUuid: null,
    timestamp: new Date(1_000_000).toISOString(),
    cwd: "/ws",
    sessionId: "resume-1",
    message: {
      model: "claude-opus-5",
      // SAID SOMETHING, so the headless summarizer has a conversation to read.
      content: [{ type: "text", text: "The parser fix is in." }],
      usage: {
        input_tokens: 0,
        cache_creation_input_tokens: 0,
        cache_read_input_tokens: FIXTURE_CONTEXT_TOKENS,
        cache_creation: { ephemeral_1h_input_tokens: 0, ephemeral_5m_input_tokens: 1 },
      },
    },
    ...overrides,
  };
}

/**
 * One assistant line whose request, at `atMs`, bought the cache tier `ttlMs`,
 * with a context UNDER the cold-gate floor so a lapsed resume still starts.
 */
function cacheLine(atMs: number, ttlMs: number): Record<string, unknown> {
  return assistantLine({
    timestamp: new Date(atMs).toISOString(),
    message: {
      model: "claude-opus-5",
      usage: {
        input_tokens: 0,
        cache_creation_input_tokens: 1,
        cache_read_input_tokens: 500,
        cache_creation:
          ttlMs === CACHE_TTL_1H_MS
            ? { ephemeral_1h_input_tokens: 1, ephemeral_5m_input_tokens: 0 }
            : { ephemeral_1h_input_tokens: 0, ephemeral_5m_input_tokens: 1 },
      },
    },
  });
}

/** One assistant line whose context is UNDER the cold-gate floor. */
function smallAssistantLine(): Record<string, unknown> {
  return assistantLine({
    message: {
      model: "claude-opus-5",
      usage: {
        input_tokens: 0,
        cache_creation_input_tokens: 0,
        cache_read_input_tokens: 500,
        cache_creation: { ephemeral_1h_input_tokens: 0, ephemeral_5m_input_tokens: 1 },
      },
    },
  });
}

function harness(
  options: {
    nowMs?: number;
    /** A clock that MOVES, for a suite that measures an elapsed time; wins over `nowMs`. */
    clock?: () => number;
    lockThrows?: boolean;
    /** Make the WORKSPACE claim refuse, so its own conversation_owned arm shows. */
    workspaceLockThrows?: boolean;
    /** How much later than now the cold gate judges a transcript. */
    coldGateLaterMs?: number;
    /** What every scripted query answers `backgroundTasks` with. */
    backgroundTasks?: boolean;
    /** Make `backgroundTasks` reject, so the fail-open path is exercised. */
    backgroundTasksThrows?: boolean;
    /** What the scripted query answers `mcpServerStatus` with. */
    mcp?: McpServerStatusLike[];
    /** The teardown's per-wait budget, so a hang suite does not sit out five seconds. */
    watcherConclusionBudgetMs?: number;
    /** Leave every scripted query's stream standing after `close()`. */
    closeLeavesStreamOpen?: boolean;
    /** The LAST-RESORT bound on a child that answers nothing at all. */
    initTimeoutMs?: number;
    /** The filesystem the engine's watch on the vendor's skills reads; an empty fake when unset. */
    skillWatchFs?: SkillWatchFs;
    /** How long StartSession waits for its one control round-trip to answer. */
    liveSignalTimeoutMs?: number;
    /** How long a replaced query's vendor child may take to exit. */
    vendorExitBoundMs?: number;
    /** The sleep a start waits on while MCP servers are pending; a suite's own, so no clock is waited on. */
    mcpSettleSleep?: (ms: number) => Promise<void>;
    /** The `--fake` run's switch: no wait for the offline vendor's permanently pending fixture. */
    skipMcpSettle?: boolean;
    /**
     * HOLD THE PROVEN-LIVE SIGNAL on every scripted query.
     *
     * `supportedModels()` is what a start settles on, and a scripted query
     * answers it in a microtask — so a suite whose subject settles a start
     * BEFORE the live signal (a blocking hook, an error result, a stream that
     * ends, the silence bound) never reaches its subject without this.
     */
    holdLiveSignal?: boolean;
    /** Refuse to create any query after this many have been created. */
    createQueryFailsFrom?: number;
    /**
     * Refuse EXACTLY the nth query creation (0-based), letting the rest through.
     *
     * The keep-alive rewind's recovery opens a SECOND query after the one it
     * was refused, so a suite that has to fail only the rewind cannot use
     * `createQueryFailsFrom`, which would take the recovery down with it.
     */
    createQueryFailsAt?: number;
    /**
     * Reject EVERY `createQuery` with this exact value.
     *
     * Distinct from `createQueryFailsFrom`, which always rejects with an
     * `Error`: the SDK is a foreign boundary and a rejection that is not an
     * `Error` is exactly what the engine's `String(err)` arms exist for.
     */
    createQueryRejection?: unknown;
    /** Throw this exact value out of the SESSION claim, Error or not. */
    lockRefusal?: unknown;
    /** The SESSION claim itself, in place of the recording one, for a suite whose subject is the claim's timing. */
    acquireLock?: (sessionId: string) => LockRelease | Promise<LockRelease>;
    /** Throw this exact value out of the WORKSPACE claim, Error or not. */
    workspaceLockRefusal?: unknown;
    /** Build the engine with NO scheduler, the way a real session does. */
    withoutScheduler?: boolean;
    /** Build the engine with NEITHER lock injected, the way `main.ts` does. */
    withoutLockInjection?: boolean;
    /** Build the engine with NO `endProcess`, the way an in-process build does. */
    withoutEndProcess?: boolean;
    /**
     * Pull the prompt stream the engine hands the vendor, as the real SDK does.
     *
     * `ScriptedQuery` never touches `spec.prompt`, so nothing normally exercises
     * the push-to-pull bridge the engine submits every prompt through.
     */
    drainPrompts?: string[];
    /** Like `drainPrompts`, but keeps every send WHOLE, client uuid and all. */
    drainSends?: SdkUserMessage[];
    /** Reach each scripted query the moment it is created, before it is returned. */
    onQueryCreated?: (query: ScriptedQuery, spec: QuerySpec, index: number) => void;
    /** Reach each headless inference call the moment it is created, before it is returned. */
    onInferenceCreated?: (query: ScriptedQuery, spec: InferenceSpec, index: number) => void;
    /** Refuse to create any headless inference call after this many have been created. */
    createInferenceFailsFrom?: number;
    /** Reject EVERY `createInference` with this exact value, Error or not. */
    createInferenceRejection?: unknown;
    /**
     * Build the engine with a DIFFERENT module graph's `createEngine`.
     *
     * The one caller is the durable-log poisoning scenario: the shim's logger
     * is a process-wide singleton and a poisoning is one-way, so that test
     * takes its own `log.ts` and needs the engine that registers on it to come
     * from the same graph. Everything else gets this file's own engine.
     */
    engineFactory?: typeof createEngine;
    /** The engine's subscription to the log sink's poisoning (EngineDeps). */
    onLogSinkPoisoned?: (listener: (cause: Error) => void) => () => void;
    /** The vendor's session fork; absent: a fork no test asked for fails the test. */
    forkVendorSession?: ForkVendorSession;
    /**
     * Build over an EXISTING pair of directories, the way a restarted shim
     * comes back over the state its predecessor left.
     */
    over?: { stateDir: string; configDir: string };
    /** Hold every vendor child outside the shim, as `main.ts` does; the shape of the state is `v1`. */
    holdVendorChild?: boolean;
    /** The shape of the state this build writes and reads, in place of `v1`; null states none. */
    carryShape?: string | null;
    /** The minter of a fresh conversation's vendor session id (EngineDeps). */
    mintVendorSessionId?: () => string;
  } = {},
): Harness {
  const stateDir = options.over?.stateDir ?? scratch();
  const configDir = options.over?.configDir ?? scratch();
  /** Creations that were REFUSED, which `queries` does not count. */
  let refusedQueries = 0;
  const cwd = "/ws";
  const persistence = new RecordingPersistence();
  const fold = new RecordingFold();
  const scheduler = new ManualScheduler();
  const networkScheduler = new ManualScheduler();
  const retryScheduler = new ManualScheduler();
  const probe = new ScriptedProbe();
  const queries: { spec: QuerySpec; query: ScriptedQuery }[] = [];
  const inferences: { spec: InferenceSpec; query: ScriptedQuery }[] = [];
  const locks: string[] = [];
  const released: string[] = [];
  const workspaceLocks: string[] = [];
  const exits: number[] = [];
  const left: (SessionLeft | undefined)[] = [];
  const children: ScriptedHeldChild[] = [];
  const carryShape = options.carryShape === undefined ? "v1" : options.carryShape;
  const minted: string[] = [];
  const engine = (options.engineFactory ?? createEngine)({
    ...(options.withoutEndProcess === true ? {} : {
          endProcess: (code: number, how?: SessionLeft) => {
            exits.push(code);
            left.push(how);
          },
        }),
    ...(options.holdVendorChild === true ? { holdVendorChild: HELD_AT } : {}),
    ...(carryShape === null ? {} : { carryShape }),
    // ONE LOOK: no case waits for a blocker to pass, which is detach.test.ts's subject.
    detachBusyBoundMs: 0,
    ...(options.onLogSinkPoisoned === undefined ? {} : { onLogSinkPoisoned: options.onLogSinkPoisoned }),
    persistence,
    fold,
    forkVendorSession: options.forkVendorSession ?? unexpectedVendorFork,
    createInference: (spec) => {
      if (options.createInferenceRejection !== undefined) return Promise.reject(options.createInferenceRejection);
      if (options.createInferenceFailsFrom !== undefined && inferences.length >= options.createInferenceFailsFrom) {
        return Promise.reject(new Error("the vendor refused another inference call"));
      }
      const query = new ScriptedQuery();
      const index = inferences.length;
      inferences.push({ spec, query });
      options.onInferenceCreated?.(query, spec, index);
      return Promise.resolve(query);
    },
    createQuery: (spec) => {
      if (options.createQueryRejection !== undefined) return Promise.reject(options.createQueryRejection);
      if (options.createQueryFailsFrom !== undefined && queries.length >= options.createQueryFailsFrom) {
        return Promise.reject(new Error("the vendor refused another query"));
      }
      if (options.createQueryFailsAt === queries.length + refusedQueries) {
        refusedQueries++;
        return Promise.reject(new Error("No message found with message.uuid of: assistant-uuid"));
      }
      const query = new ScriptedQuery();
      if (options.backgroundTasks === true) query.backgroundTaskAnswer = true;
      if (options.backgroundTasksThrows === true) {
        query.backgroundTasks = () => Promise.reject(new Error("the vendor cannot answer"));
      }
      if (options.mcp !== undefined) query.mcp = options.mcp;
      if (options.closeLeavesStreamOpen === true) query.closeLeavesStreamOpen = true;
      if (options.holdLiveSignal === true) query.holdModels();
      const index = queries.length;
      queries.push({ spec, query });
      const asksHeld = spec.heldChild;
      if (asksHeld !== undefined) {
        const base = path.join(stateDir, `child-${index}`);
        const ref =
          asksHeld.source.kind === "attach"
            ? asksHeld.source.cut.child
            : { socket: `${base}.sock`, exitFile: `${base}.exit`, stderrFile: `${base}.err`, stderrRead: 0, holderPid: 999_999_999 };
        const child = new ScriptedHeldChild(ref, (token) => query.emit({ type: BARRIER_TYPE, token } as never));
        if (asksHeld.source.kind === "spawn") asksHeld.source.record(ref);
        children.push(child);
        asksHeld.onHeld(child);
      }
      options.onQueryCreated?.(query, spec, index);
      const sends = options.drainSends;
      if (sends !== undefined) {
        void (async (): Promise<void> => {
          for await (const message of spec.prompt) sends.push(message);
        })();
      }
      const drained = options.drainPrompts;
      if (drained !== undefined) {
        void (async (): Promise<void> => {
          for await (const message of spec.prompt) {
            drained.push(typeof message.message.content === "string" ? message.message.content : "");
          }
          drained.push("<end>");
        })();
      }
      return Promise.resolve(query);
    },
    runtime: { shimBuildSha: "sha", sdkVersion: "0.3.220" },
    ...(options.mintVendorSessionId === undefined ? {} : { mintVendorSessionId: options.mintVendorSessionId }),
    newUuid: () => {
      const uuid = `00000000-0000-4000-8000-${String(minted.length + 1).padStart(12, "0")}`;
      minted.push(uuid);
      return uuid;
    },
    // THE PRODUCTION DERIVATION, observed: every prompt uuid the engine derives
    // is recorded in send order beside the keep-alive's minted ones.
    promptUuid: (turnId: string) => {
      const uuid = promptVendorUuid(turnId);
      minted.push(uuid);
      return uuid;
    },
    env: { stateDir, configDir, cwd },
    skillWatchFs: options.skillWatchFs ?? new FakeSkillWatchFs(),
    nowMs: options.clock ?? (() => options.nowMs ?? 1_000_100),
    probeApiReachable: probe.probe,
    networkResumeScheduler: networkScheduler,
    vendorErrorRetryScheduler: retryScheduler,
    ...(options.withoutScheduler === true ? {} : { scheduler }),
    ...(options.initTimeoutMs === undefined ? {} : { initTimeoutMs: options.initTimeoutMs }),
    ...(options.liveSignalTimeoutMs === undefined
      ? {}
      : { liveSignalTimeoutMs: options.liveSignalTimeoutMs }),
    ...(options.vendorExitBoundMs === undefined ? {} : { vendorExitBoundMs: options.vendorExitBoundMs }),
    ...(options.mcpSettleSleep === undefined ? {} : { mcpSettleSleep: options.mcpSettleSleep }),
    ...(options.skipMcpSettle === true ? { skipMcpSettle: true } : {}),
    ...(options.coldGateLaterMs === undefined ? {} : { coldGateLaterMs: options.coldGateLaterMs }),
    ...(options.watcherConclusionBudgetMs === undefined
      ? {}
      : { watcherConclusionBudgetMs: options.watcherConclusionBudgetMs }),
    ...(options.withoutLockInjection === true
      ? {}
      : {
          acquireLock: options.acquireLock ?? ((sessionId: string): (() => void) => {
            if (options.lockThrows === true) throw new LockHeldError("locked by another shim");
            if (options.lockRefusal !== undefined) throw options.lockRefusal;
            locks.push(sessionId);
            return () => {
              released.push(sessionId);
            };
          }),
        }),
    // STUBBED LIKE THE SESSION CLAIM. The workspace lock moved into
    // StartSession, so a unit test that left it real would take a kernel lock
    // on whatever directory the harness names.
    ...(options.withoutLockInjection === true
      ? {}
      : {
          acquireWorkspaceLock: (dir: string): (() => void) => {
            if (options.workspaceLockThrows === true) throw new LockHeldError("locked by another shim");
            if (options.workspaceLockRefusal !== undefined) throw options.workspaceLockRefusal;
            workspaceLocks.push(dir);
            return () => {
              released.push(`workspace:${dir}`);
            };
          },
        }),
  });
  return {
    engine,
    persistence,
    fold,
    scheduler,
    networkScheduler,
    retryScheduler,
    probe,
    queries,
    inferences,
    stateDir,
    configDir,
    cwd,
    locks,
    workspaceLocks,
    released,
    exits,
    left,
    children,
    minted,
  };
}

/**
 * A headless summarizer that READS each call's prompt before it answers, so a
 * test can assert what the summarizer was asked: every prompt lands in
 * PROMPTS, in order, and each call answers ANSWER(its index) as its summary
 * (with an init naming its model first, as the vendor opens every query).
 * Answering only after the prompt arrived orders the record before the
 * summary, so nothing waits on time.
 */
function readingSummarizer(
  prompts: string[],
  answer: (index: number) => string = () => "done",
): (query: ScriptedQuery, spec: InferenceSpec, index: number) => void {
  return (query, spec, index) => {
    void (async (): Promise<void> => {
      for await (const message of spec.prompt) {
        const content = message.message.content;
        prompts.push(typeof content === "string" ? content : JSON.stringify(content));
        query.emit(initMessage());
        query.emit({
          ...(resultMessage(`00000000-0000-4000-8000-${String(900 + index).padStart(12, "0")}`) as unknown as Record<string, unknown>),
          result: answer(index),
        } as never);
        return;
      }
    })();
  };
}

function freshRequest(): shimv1.StartSessionRequest {
  return create(shimv1.StartSessionRequestSchema, {
    workspaceName: "parser-fix",
    profile: agentProfile(),
    source: {
      case: "fresh",
      value: create(shimv1.StartSessionFreshSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-opus-5" }),
        permissionMode: create(conversationv1.AgentPermissionModeSchema, {
          mode: { case: "default", value: create(conversationv1.AgentPermissionModeDefaultSchema, {}) },
        }),
      }),
    },
  });
}

/** A fresh start naming NEITHER model nor permission mode. */
function freshRequestNoFacts(): shimv1.StartSessionRequest {
  return create(shimv1.StartSessionRequestSchema, {
    workspaceName: "parser-fix",
    profile: agentProfile(),
    source: { case: "fresh", value: create(shimv1.StartSessionFreshSchema, {}) },
  });
}

/** A fresh start naming NO model: the SDK's own default takes effect. */
function freshRequestNoModel(): shimv1.StartSessionRequest {
  return create(shimv1.StartSessionRequestSchema, {
    workspaceName: "parser-fix",
    profile: agentProfile(),
    source: {
      case: "fresh",
      value: create(shimv1.StartSessionFreshSchema, {
        permissionMode: create(conversationv1.AgentPermissionModeSchema, {
          mode: { case: "default", value: create(conversationv1.AgentPermissionModeDefaultSchema, {}) },
        }),
      }),
    },
  });
}

function resumeRequest(
  vendorSessionId: string,
  remediation?: conversationv1.SessionColdRemediation,
  options: {
    rebind?: boolean;
    rolledBackTurns?: readonly string[];
    model?: string;
    inheritedBooks?: readonly string[];
    permissionMode?: conversationv1.AgentPermissionMode;
  } = {},
): shimv1.StartSessionRequest {
  return create(shimv1.StartSessionRequestSchema, {
    workspaceName: "parser-fix",
    profile: agentProfile(),
    source: {
      case: "resume",
      value: create(shimv1.StartSessionResumeSchema, {
        vendorSessionId,
        rolledBackTurns: (options.rolledBackTurns ?? []).map((value) => create(conversationv1.TurnIdSchema, { value })),
        inheritedBooks: (options.inheritedBooks ?? []).map((value) => create(conversationv1.AgentIdSchema, { value })),
        ...(remediation === undefined ? {} : { coldRemediation: remediation }),
        ...(options.rebind === true
          ? { rebind: create(shimv1.StartSessionRebindSchema, {}) }
          : {}),
        ...(options.model === undefined ? {} : { model: create(conversationv1.AgentModelSchema, { name: options.model }) }),
        ...(options.permissionMode === undefined ? {} : { permissionMode: options.permissionMode }),
      }),
    },
  });
}

/**
 * SummarizeConversation's `compact` of VENDOR_SESSION_ID, as the daemon asks it
 * before a start whose remediation is `compact`. No model names the session's
 * own.
 */
function compactRequest(
  vendorSessionId: string,
  options: { rolledBackTurns?: readonly string[]; model?: string; scope?: conversationv1.SessionCompactScope } = {},
): shimv1.SummarizeConversationRequest {
  return create(shimv1.SummarizeConversationRequestSchema, {
    workspaceName: "parser-fix",
    profile: agentProfile(),
    summarizer: create(conversationv1.SessionColdCompactSchema, {
      scope: options.scope ?? conversationv1.SessionCompactScope.ALL,
      ...(options.model === undefined ? {} : { model: create(conversationv1.AgentModelSchema, { name: options.model }) }),
    }),
    use: {
      case: "compact",
      value: create(shimv1.SummarizeConversationCompactSchema, {
        vendorSessionId,
        rolledBackTurns: (options.rolledBackTurns ?? []).map((value) => create(conversationv1.TurnIdSchema, { value })),
      }),
    },
  });
}

/**
 * A start whose remediation is `compact`, asked the daemon's way: the
 * compaction first (SummarizeConversation, for the same conversation, scope,
 * model and rolled-back turns), then the start. A compaction that is refused
 * fails the test, since every caller here expects it written.
 */
async function startCompacted(h: Harness, request: shimv1.StartSessionRequest): Promise<shimv1.StartSessionResponse> {
  const resume = request.source.case === "resume" ? request.source.value : undefined;
  const remediation = resume?.coldRemediation?.remediation;
  if (resume === undefined || remediation?.case !== "compact") {
    throw new Error("startCompacted: the request is not a resume naming compact");
  }
  const summarizer = remediation.value;
  const compacted = await h.engine.summarizeConversation(
    compactRequest(resume.vendorSessionId, {
      rolledBackTurns: resume.rolledBackTurns.map((turn) => turn.value),
      scope: summarizer.scope,
      ...(summarizer.model === undefined ? {} : { model: summarizer.model.name }),
    }),
  );
  if (compacted.result.case !== "success") {
    throw new Error(`startCompacted: the compaction was refused: ${compacted.result.value?.detail ?? "no result"}`);
  }
  return h.engine.startSession(request);
}

/** Persist a main AgentId for the harness's workspace, as an earlier session would. */
function persistIdentity(h: Harness, originalVendorSessionId: string): void {
  const file = agentIdPath(h.stateDir, workspaceLockKey(h.cwd));
  mkdirSync(path.dirname(file), { recursive: true });
  writeFileSync(
    file,
    JSON.stringify({
      original_vendor_session_id: originalVendorSessionId,
      workspace_key: workspaceLockKey(h.cwd),
      minted_at_ms: 1,
    }),
    "utf8",
  );
}

/**
 * Wait for the engine to have asked for its nth query.
 *
 * StartSession awaits several things before it creates one (the identity file,
 * the lock), so a single microtask tick is not enough — and polling a condition
 * is the only honest way to wait for an async step with no completion signal of
 * its own.
 */
async function untilQuery(h: Harness, index: number): Promise<{ spec: QuerySpec; query: ScriptedQuery }> {
  for (let attempt = 0; attempt < 200; attempt++) {
    const created = h.queries[index];
    if (created !== undefined) return created;
    await new Promise((resolve) => setImmediate(resolve));
  }
  throw new Error(`no query was created at index ${index}`);
}

/** The pre-minted id a fresh binding carries. */
function freshSessionId(spec: QuerySpec): string {
  return spec.binding.kind === "fresh" ? spec.binding.sessionId : "";
}

/**
 * A started session with a transcript on disk — the state `Hibernate` acts on.
 *
 * The vendor session id comes back with it because every hibernation assertion
 * is about THAT conversation's transcript and THAT conversation's mark.
 */
async function hibernatable(): Promise<Harness & { vendorSessionId: string }> {
  const h = harness();
  await started(h);
  const vendorSessionId = freshSessionId((await untilQuery(h, 0)).spec);
  writeTranscript(h.configDir, h.cwd, vendorSessionId, [assistantLine({ sessionId: vendorSessionId })]);
  return { ...h, vendorSessionId };
}

/** Bring a fresh session up: start it, and answer the vendor's init. */
/** The vendor's `task_started` for one task: FIELDS over a shell run's defaults. */
function taskStartedMessage(fields: Record<string, unknown> = {}): SdkMessage {
  return {
    type: "system",
    subtype: "task_started",
    task_id: "t01",
    tool_use_id: "toolu_run",
    task_type: "local_bash",
    description: "sleep 600",
    uuid: "00000000-0000-4000-8000-0000000000d0",
    session_id: "s",
    ...fields,
  } as never;
}

/**
 * THE VENDOR PROCESS RUNS `toolUseId`'s TASK: a background `task_started`, so
 * the live table -- the one source of the live-work level and of a
 * re-announcement's membership (conversation.v1 SessionLiveWork) -- holds it.
 */
async function vendorRunsLive(h: Harness, toolUseId: string, taskType: string): Promise<void> {
  await h.engine.onSdkMessage(
    taskStartedMessage({
      task_id: `task-${toolUseId}`,
      tool_use_id: toolUseId,
      task_type: taskType,
      description: "live work",
      is_backgrounded: true,
      uuid: "00000000-0000-4000-8000-0000000000e0",
    }),
  );
}

async function started(h: Harness): Promise<shimv1.StartSessionResponse> {
  const pending = h.engine.startSession(freshRequest());
  const first = await untilQuery(h, 0);
  const sessionId = freshSessionId(first.spec);
  first.query.emit(initMessage({ sessionId }));
  return pending;
}

/** The refusal locks.ts raises when this shim's own lock holder would not spawn. */
function unspawnableHolder(): LockHolderUnavailableError {
  return new LockHolderUnavailableError(
    "/missing/shim-lock",
    { kind: "spawnFailed", osError: "spawn /missing/shim-lock ENOENT" },
    "shim-session-lock: the lock holder /missing/shim-lock could not be spawned: spawn /missing/shim-lock ENOENT",
  );
}

/** The refusal locks.ts raises when this shim's own lock holder exited 1 before holding the lock. */
function exitedHolder(): LockHolderUnavailableError {
  return new LockHolderUnavailableError(
    "/bin/shim-lock",
    { kind: "exited", code: 1, stderr: "EACCES" },
    "shim-session-lock: the lock holder /bin/shim-lock exited with code 1 before taking the lock (EACCES)",
  );
}

function failureCause(response: shimv1.StartSessionResponse): string | undefined {
  return response.result.case === "failure" ? response.result.value.cause.case : undefined;
}

/** The retry label a `vendor_start_failed` refusal carries, or undefined for any other answer. */
function retryLabel(response: shimv1.StartSessionResponse | shimv1.SummarizeConversationResponse): string | undefined {
  return vendorFailure(response)?.retry.case;
}

/**
 * The vendor failure a refused start (`vendor_start_failed`) or a refused
 * summary (`summarizer_failed`) carries; undefined for any other answer.
 */
function vendorFailure(
  response: shimv1.StartSessionResponse | shimv1.SummarizeConversationResponse,
): shimv1.StartSessionVendorStartFailed | undefined {
  if (response.result.case !== "failure") return undefined;
  const cause = response.result.value.cause;
  return cause.case === "vendorStartFailed" || cause.case === "summarizerFailed" ? cause.value : undefined;
}

/**
 * The API refusal kind a REJECTED vendor start or summary carries, `"none"`
 * for a rejection that carries none, and undefined for any other answer.
 */
function rejectedApiFailureKind(
  response: shimv1.StartSessionResponse | shimv1.SummarizeConversationResponse,
): string | undefined {
  const failed = vendorFailure(response);
  if (failed?.retry.case !== "rejected") return undefined;
  return failed.retry.value.apiFailure?.kind.case ?? "none";
}

beforeEach(() => {
  resetAgentBinaryVersionForTest();
  recordAgentBinaryVersion("2.1.999");
});


/**
 * Ask the shim for a keep-alive the way the daemon does (shim.v1.SendKeepalive):
 * the daemon drives every beat, so no cadence timer fires one (owner ruling,
 * 2026-10-26). Not awaited, as a timer's beat was not: the caller drains.
 */
function keepaliveNow(h: Harness): void {
  void h.engine.sendKeepalive(create(shimv1.SendKeepaliveRequestSchema, {}));
}

describe("StartSession's session profile", () => {
  it.each([
    {
      name: "an agent profile",
      wire: (): shimv1.SessionProfile => agentProfile(),
      want: { kind: "agent", standing: { kind: "linked_workspace" }, landing: "through_queue", tools: { chessBoard: false } },
    },
    {
      name: "a chat profile",
      wire: (): shimv1.SessionProfile =>
        create(shimv1.SessionProfileSchema, { kind: { case: "chat", value: { systemPrompt: { text: "Answer questions." } } } }),
      want: { kind: "chat", systemPrompt: "Answer questions." },
    },
  ])("hands the query $name", async ({ wire, want }) => {
    // Arrange.
    const h = harness();
    const request = freshRequest();
    request.profile = wire();

    // Act.
    const pending = h.engine.startSession(request);
    const first = await untilQuery(h, 0);
    first.query.emit(initMessage({ sessionId: freshSessionId(first.spec) }));
    await pending;

    // Assert.
    expect(first.spec.profile).toEqual(want);
  });
});

describe("StartSession, fresh", () => {
  it("pre-mints the vendor session id and binds fresh", async () => {
    const h = harness();
    await started(h);

    expect(h.queries[0]?.spec.binding.kind).toBe("fresh");
  });

  it("hands the query the workspace's name StartSession stated", async () => {
    // Arrange, Act.
    const h = harness();
    await started(h);

    // Assert.
    expect(h.queries[0]?.spec.workspaceName).toBe("parser-fix");
  });

  it("declares the pre-minted AgentId absent from the store, so no book is asked for", async () => {
    // Arrange.
    const h = harness();

    // Act.
    await started(h);

    // Assert. The id is a uuid minted moments ago; the store cannot hold a book
    // for it until this session's first write lands.
    expect(h.persistence.mintedAgents).toEqual([h.persistence.producer]);
  });

  it("adopts the pre-minted id as the main AgentId (R9)", async () => {
    const h = harness();
    const response = await started(h);
    const minted = h.queries[0]?.spec.binding.kind === "fresh" ? h.queries[0].spec.binding.sessionId : "";

    expect(
      response.result.case === "success" ? response.result.value.session?.vendorSessionId : undefined,
    ).toBe(minted);
  });

  it("takes the SESSION LOCK before the SDK is touched", async () => {
    // Two shims that both started a query would already be two writers on one
    // transcript by the time either discovered the other.
    const h = harness();
    await started(h);

    expect(h.locks).toHaveLength(1);
  });

  it("refuses with conversation_owned when another shim holds the lock", async () => {
    const h = harness({ lockThrows: true });

    expect(failureCause(await h.engine.startSession(freshRequest()))).toBe("conversationOwned");
  });

  it("does not create a query when the lock is refused", async () => {
    const h = harness({ lockThrows: true });
    await h.engine.startSession(freshRequest());

    expect(h.queries).toHaveLength(0);
  });

  it("reports the build identity the daemon compares against its deploy stamp", async () => {
    const h = harness();
    const response = await started(h);

    expect(
      response.result.case === "success" ? response.result.value.session?.runtime?.shimBuildSha : undefined,
    ).toBe("sha");
  });

  it("reports the agent binary version the vendor's own init stated", async () => {
    const h = harness();
    const response = await started(h);

    expect(
      response.result.case === "success"
        ? response.result.value.session?.runtime?.agentBinaryVersion
        : undefined,
    ).toBe("2.1.999");
  });

  it("passes NO model to the SDK when the fresh start named none", async () => {
    // Optional since landing 7: UNSET means the SDK's own default, and naming
    // an empty model would override that default with nothing.
    const h = harness();
    const pending = h.engine.startSession(freshRequestNoModel());
    const first = await untilQuery(h, 0);
    first.query.emit(
      initMessage({
        sessionId: first.spec.binding.kind === "fresh" ? first.spec.binding.sessionId : "",
        model: "claude-sonnet-5",
      }),
    );
    await pending;

    expect(h.queries[0]?.spec.model).toBeUndefined();
  });

  it("passes auto to the SDK when the fresh start named NO permission mode", async () => {
    // Owner ruling 2026-09-14: the unstated mode is `auto`, never the vendor's
    // `default`.
    const h = harness();
    const pending = h.engine.startSession(freshRequestNoFacts());
    const first = await untilQuery(h, 0);
    first.query.emit(
      initMessage({
        sessionId: first.spec.binding.kind === "fresh" ? first.spec.binding.sessionId : "",
      }),
    );
    await pending;

    expect(h.queries[0]?.spec.permissionMode).toBe("auto");
  });

  it("leaves effective_model UNSTATED when none was named and no init has landed", async () => {
    // THE MODEL IS AN INIT FACT, AND INIT COMES WITH THE FIRST TURN. A start
    // that named no model has not been told which one took effect, and the
    // fixed schema draws absence — inventing a name here would put a model in
    // every surface that nothing has actually chosen.
    const h = harness();

    const response = await h.engine.startSession(freshRequestNoModel());

    expect(
      response.result.case === "success"
        ? response.result.value.session?.effectiveModel?.name
        : undefined,
    ).toBe("");
  });

  it("pushes the model the SDK chose when the first turn's init names it", async () => {
    // AND THEN IT IS TOLD. The init that rides the first turn carries the model
    // the SDK settled on, and it reaches every surface as the same
    // `model_changed` a mid-session switch does.
    const h = harness();

    const seen = await pushedUpdates(
      h,
      (update) => (update.case === "modelChanged" ? update.value.effectiveModel?.name : undefined),
      async () => {
        await h.engine.startSession(freshRequestNoModel());
        h.queries[0]?.query.emit(
          initMessage({ sessionId: freshSessionId(h.queries[0].spec), model: "claude-sonnet-5" }),
        );
        await untilPushed(h.engine.pushes, "expect(h.queries[0]?.query.calls).toContain('supportedModels');", () =>
          holds(() => {
            expect(h.queries[0]?.query.calls).toContain("supportedModels");
          }),
        );
      },
    );

    expect(seen).toContain("claude-sonnet-5");
  });

  it("reports the model catalog from the vendor", async () => {
    // The catalog is set BEFORE the query is handed over: the start's own
    // live-signal round-trip reads it, so a suite that set it afterwards would
    // be asserting against the read that already happened.
    const h = harness({
      onQueryCreated: (query) => {
        query.models = [
          { value: "claude-opus-5", displayName: "Opus 5", description: "the big one", supportsEffort: true, supportedEffortLevels: ["low", "high"] },
        ];
      },
    });
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);
    first.query.emit(
      initMessage({ sessionId: first.spec.binding.kind === "fresh" ? first.spec.binding.sessionId : "" }),
    );
    const response = await pending;

    expect(
      response.result.case === "success"
        ? response.result.value.session?.modelCatalog.map((option) => option.model?.name)
        : undefined,
    ).toEqual(["claude-opus-5"]);
  });

  it("states declared model capabilities and leaves undeclared ones unstated", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.models = [{ value: "m", displayName: "M", description: "d" }];
      },
    });
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);
    first.query.emit(
      initMessage({ sessionId: first.spec.binding.kind === "fresh" ? first.spec.binding.sessionId : "" }),
    );
    const response = await pending;

    expect(
      response.result.case === "success"
        ? response.result.value.session?.modelCatalog[0]?.capabilities
        : undefined,
    ).toBeUndefined();
  });

  it("starts a fresh conversation under the vendor session id its injected minter names", async () => {
    const h = harness({ mintVendorSessionId: () => "11111111-1111-4111-8111-111111111111" });

    await started(h);

    expect(freshSessionId(h.queries[0].spec)).toBe("11111111-1111-4111-8111-111111111111");
  });

  it("mints a fresh conversation's vendor session id at random when none is injected", async () => {
    const first = harness();
    const second = harness();

    await started(first);
    await started(second);

    expect(freshSessionId(first.queries[0].spec)).not.toBe(freshSessionId(second.queries[0].spec));
  });

  it("refuses a SECOND StartSession — one shim serves exactly one session", async () => {
    const h = harness();
    await started(h);

    expect(failureCause(await h.engine.startSession(freshRequest()))).toBe("alreadyStarted");
  });

  it("refuses with vendor_start_failed when the query cannot be created", async () => {
    const h = harness();
    const engine = createEngine({
      probeApiReachable: new ScriptedProbe().probe,
      persistence: h.persistence,
      fold: h.fold,
      forkVendorSession: unexpectedVendorFork,
      createInference: unexpectedInference,
      createQuery: () => Promise.reject(new Error("the mocked vendor is not implemented")),
      runtime: { shimBuildSha: "sha", sdkVersion: "0.3.220" },
      env: { stateDir: h.stateDir, configDir: h.configDir, cwd: h.cwd },
      skillWatchFs: new FakeSkillWatchFs(),
      nowMs: () => 1,
      scheduler: h.scheduler,
      acquireLock: () => () => undefined,
      acquireWorkspaceLock: () => () => undefined,
    });

    expect(failureCause(await engine.startSession(freshRequest()))).toBe("vendorStartFailed");
  });

  it("releases the session lock when the vendor start fails", async () => {
    const h = harness();
    const engine = createEngine({
      probeApiReachable: new ScriptedProbe().probe,
      persistence: h.persistence,
      fold: h.fold,
      forkVendorSession: unexpectedVendorFork,
      createInference: unexpectedInference,
      createQuery: () => Promise.reject(new Error("no")),
      runtime: { shimBuildSha: "sha", sdkVersion: "0.3.220" },
      env: { stateDir: h.stateDir, configDir: h.configDir, cwd: h.cwd },
      skillWatchFs: new FakeSkillWatchFs(),
      nowMs: () => 1,
      scheduler: h.scheduler,
      acquireLock: (id) => {
        h.locks.push(id);
        return () => {
          h.released.push(id);
        };
      },
      acquireWorkspaceLock: (dir) => {
        h.workspaceLocks.push(dir);
        return () => {
          h.released.push(`workspace:${dir}`);
        };
      },
    });
    await engine.startSession(freshRequest());

    expect(h.released).toEqual(expect.arrayContaining([expect.stringMatching(/^workspace:/)]));
  });

  it("UN-NAMES the record plane's writer when the vendor start fails", async () => {
    // A failed start settled an identity and named the writer from it, then
    // abandoned the attempt. Leaving the name behind made the NEXT StartSession
    // — which settles a different identity — hit setProducer's re-key guard and
    // escape as an unhandled Internal, on a verb that has a typed refusal for
    // every real condition.
    const h = harness();
    const engine = createEngine({
      probeApiReachable: new ScriptedProbe().probe,
      persistence: h.persistence,
      fold: h.fold,
      forkVendorSession: unexpectedVendorFork,
      createInference: unexpectedInference,
      createQuery: () => Promise.reject(new Error("no")),
      runtime: { shimBuildSha: "sha", sdkVersion: "0.3.220" },
      env: { stateDir: h.stateDir, configDir: h.configDir, cwd: h.cwd },
      skillWatchFs: new FakeSkillWatchFs(),
      nowMs: () => 1,
      scheduler: h.scheduler,
      acquireLock: () => () => undefined,
      acquireWorkspaceLock: () => () => undefined,
    });

    await engine.startSession(freshRequest());

    expect(h.persistence.producer).toBeUndefined();
  });

  it("FORGETS the identity a failed start minted", async () => {
    // The file is written before the query is created so a crash between the
    // mint and the first record stays recoverable — but a start that never
    // reached a query left no conversation for that identity to name, and
    // keeping it would hand the next reader an AgentId for a conversation the
    // vendor never opened.
    const h = harness();
    const engine = createEngine({
      probeApiReachable: new ScriptedProbe().probe,
      persistence: h.persistence,
      fold: h.fold,
      forkVendorSession: unexpectedVendorFork,
      createInference: unexpectedInference,
      createQuery: () => Promise.reject(new Error("no")),
      runtime: { shimBuildSha: "sha", sdkVersion: "0.3.220" },
      env: { stateDir: h.stateDir, configDir: h.configDir, cwd: h.cwd },
      skillWatchFs: new FakeSkillWatchFs(),
      nowMs: () => 1,
      scheduler: h.scheduler,
      acquireLock: () => () => undefined,
      acquireWorkspaceLock: () => () => undefined,
    });

    await engine.startSession(freshRequest());

    expect(existsSync(agentIdPath(h.stateDir, workspaceLockKey(h.cwd)))).toBe(false);
  });

  it("keeps an identity an EARLIER session established when a later start fails", async () => {
    // The abandonment path may only discard what THIS attempt minted. An
    // identity a previous session persisted names a real conversation, and
    // discarding it would split that conversation's book at the failed start.
    const h = harness();
    const persistedBefore = {
      original_vendor_session_id: "established-by-an-earlier-session",
      workspace_key: workspaceLockKey(h.cwd),
      minted_at_ms: 1,
    };
    mkdirSync(path.dirname(agentIdPath(h.stateDir, workspaceLockKey(h.cwd))), {
      recursive: true,
    });
    writeFileSync(
      agentIdPath(h.stateDir, workspaceLockKey(h.cwd)),
      JSON.stringify(persistedBefore),
      "utf8",
    );
    const engine = createEngine({
      probeApiReachable: new ScriptedProbe().probe,
      persistence: h.persistence,
      fold: h.fold,
      forkVendorSession: unexpectedVendorFork,
      createInference: unexpectedInference,
      createQuery: () => Promise.reject(new Error("no")),
      runtime: { shimBuildSha: "sha", sdkVersion: "0.3.220" },
      env: { stateDir: h.stateDir, configDir: h.configDir, cwd: h.cwd },
      skillWatchFs: new FakeSkillWatchFs(),
      nowMs: () => 1,
      scheduler: h.scheduler,
      acquireLock: () => () => undefined,
      acquireWorkspaceLock: () => () => undefined,
    });

    await engine.startSession(freshRequest());

    expect(existsSync(agentIdPath(h.stateDir, workspaceLockKey(h.cwd)))).toBe(true);
  });

  it("a retry after a failed start succeeds, settling its own identity", async () => {
    // THE WHOLE POINT of leaving the engine as it was found: the shim the
    // daemon already has can serve the conversation once the condition clears.
    const h = harness();
    let starts = 0;
    const engine = createEngine({
      probeApiReachable: new ScriptedProbe().probe,
      persistence: h.persistence,
      fold: h.fold,
      forkVendorSession: unexpectedVendorFork,
      createInference: unexpectedInference,
      createQuery: (spec) => {
        starts += 1;
        if (starts === 1) return Promise.reject(new Error("the vendor was not startable yet"));
        const query = new ScriptedQuery();
        h.queries.push({ spec, query });
        return Promise.resolve(query);
      },
      runtime: { shimBuildSha: "sha", sdkVersion: "0.3.220" },
      env: { stateDir: h.stateDir, configDir: h.configDir, cwd: h.cwd },
      skillWatchFs: new FakeSkillWatchFs(),
      nowMs: () => 1,
      scheduler: h.scheduler,
      acquireLock: () => () => undefined,
      acquireWorkspaceLock: () => () => undefined,
    });
    expect(failureCause(await engine.startSession(freshRequest()))).toBe("vendorStartFailed");

    const pending = engine.startSession(freshRequest());
    const created = await untilQuery(h, 0);
    const sessionId =
      created.spec.binding.kind === "fresh" ? created.spec.binding.sessionId : "";
    created.query.emit(initMessage({ sessionId }));
    const retried = await pending;

    expect(retried.result.case).toBe("success");
    expect(h.persistence.producer).toBe(sessionId);
  });

  it("refuses conversation_owned when another shim holds the WORKSPACE lock", async () => {
    // Both claims answer the SAME arm: from the daemon's side "someone else
    // owns this conversation" is one fact, whichever kernel lock proved it.
    const h = harness({ workspaceLockThrows: true });

    expect(failureCause(await h.engine.startSession(freshRequest()))).toBe("conversationOwned");
  });

  it("a refused WORKSPACE claim releases the session lock it had already taken", async () => {
    // The session claim is taken first, so a workspace refusal must hand it
    // back; a shim that kept it would own a conversation it refused to serve.
    const h = harness({ workspaceLockThrows: true });

    await h.engine.startSession(freshRequest());

    expect(h.released).toEqual(h.locks);
  });

  it("refuses lock_holder_unavailable when the SESSION lock holder cannot be spawned", async () => {
    // Arrange: nobody owns the conversation; the shim's own helper is missing.
    const h = harness({ lockRefusal: unspawnableHolder() });

    // Act
    const response = await h.engine.startSession(freshRequest());

    // Assert
    expect(failureCause(response)).toBe("lockHolderUnavailable");
  });

  it("refuses lock_holder_unavailable when the WORKSPACE lock holder cannot be spawned", async () => {
    // Arrange
    const h = harness({ workspaceLockRefusal: unspawnableHolder() });

    // Act
    const response = await h.engine.startSession(freshRequest());

    // Assert
    expect(failureCause(response)).toBe("lockHolderUnavailable");
  });

  it("carries the holder binary and how it failed on lock_holder_unavailable", async () => {
    // Arrange
    const h = harness({ lockRefusal: unspawnableHolder() });

    // Act
    const response = await h.engine.startSession(freshRequest());

    // Assert
    const cause = response.result.case === "failure" ? response.result.value.cause : undefined;
    const failure = cause?.case === "lockHolderUnavailable" ? cause.value.failure : undefined;
    expect({ binary: failure?.binary, how: failure?.how.case }).toEqual({
      binary: "/missing/shim-lock",
      how: "spawnFailed",
    });
  });

  it("refuses a holder that EXITED before holding the lock as lock_holder_unavailable, never conversation_owned", async () => {
    // Arrange: exit 1 is the helper failing, not a genuine owner.
    const h = harness({ lockRefusal: exitedHolder() });

    // Act
    const response = await h.engine.startSession(freshRequest());

    // Assert
    expect(failureCause(response)).toBe("lockHolderUnavailable");
  });

  it("words the lock_holder_unavailable detail as the helper failing and nobody owning the conversation", async () => {
    // Arrange
    const h = harness({ lockRefusal: exitedHolder() });

    // Act
    const response = await h.engine.startSession(freshRequest());

    // Assert
    expect(response.result.case === "failure" ? response.result.value.detail : undefined).toBe(
      "this shim's lock helper /bin/shim-lock exited with code 1 before taking the lock (EACCES); " +
        "no other process is known to own this conversation",
    );
  });

  it("an unspawnable WORKSPACE holder still releases the session lock it had already taken", async () => {
    // Arrange
    const h = harness({ workspaceLockRefusal: unspawnableHolder() });

    // Act
    await h.engine.startSession(freshRequest());

    // Assert
    expect(h.released).toEqual(h.locks);
  });

  it("no lock of either kind is taken before StartSession", async () => {
    // AN INERT SHIM HOLDS NOTHING. A prelaunched shim must be able to sit
    // beside the live one it will replace, which it cannot do while holding
    // the live shim's workspace lock.
    const h = harness();

    expect(h.locks).toEqual([]);
    expect(h.workspaceLocks).toEqual([]);
  });
});

/**
 * A STARTSESSION THAT ARRIVES WHILE THIS SHIM'S OWN EARLIER START IS IN FLIGHT.
 *
 * GROUNDED, 2026-11-24T06:08Z: at a deploy handover the outgoing daemon
 * abandoned a merge's StartSession and the next daemon asked again on the same
 * shim while the first start was still opening. The second ran beside it,
 * collided with the first start's own session lock, and was refused
 * conversation_owned for an owner that did not exist, which failed the merge.
 * Every start now waits out the one in flight.
 */
describe("a StartSession while this shim's own earlier start is in flight", () => {
  const AMPLE = 60_000;
  const WAITS = "StartSession waits for this shim's own earlier start, still in flight, to settle";
  const waitedOut = (how: string): string => `StartSession waited out this shim's own earlier start, which ${how}`;
  /** How long the test lets the first start stay in flight on the engine's clock. */
  const HELD_MS = 250;

  /**
   * A session claim that answers as the kernel's flock does: a claim on an id
   * already held throws LockHeldError, and is recorded as an overlap. HELD
   * names ids another process holds from the outset.
   */
  function kernelSessionLock(held: string[] = []): {
    acquire: (id: string) => LockRelease | Promise<LockRelease>;
    claims: string[];
    overlaps: string[];
  } {
    const holding = new Set(held);
    const claims: string[] = [];
    const overlaps: string[] = [];
    return {
      claims,
      overlaps,
      acquire: (id) => {
        claims.push(id);
        if (holding.has(id)) {
          overlaps.push(id);
          throw new LockHeldError(`vendor session ${id} is locked`);
        }
        holding.add(id);
        return () => {
          holding.delete(id);
        };
      },
    };
  }

  /**
   * A session claim whose FIRST claim stays pending until the test breaks it
   * with a plain Error (a claim failure that is no owner, so the start
   * throws); every later claim is granted at once.
   */
  function breakableFirstClaim(): {
    acquire: (id: string) => LockRelease | Promise<LockRelease>;
    asked: Promise<void>;
    breakIt: () => void;
  } {
    const asked = settleable();
    const broken = settleable();
    let claims = 0;
    return {
      asked: asked.promise,
      breakIt: () => {
        broken.resolve();
      },
      acquire: async () => {
        claims += 1;
        if (claims === 1) {
          asked.resolve();
          await broken.promise;
          throw new Error("the session claim broke");
        }
        return () => undefined;
      },
    };
  }

  /** A harness over a warm transcript for resume-1 whose FIRST query holds its live signal, on a clock the test moves. */
  function inFlightHarness(acquireLock: (id: string) => LockRelease | Promise<LockRelease>): { h: Harness; clock: { now: number } } {
    const clock = { now: 1_000_100 };
    const h = harness({
      clock: () => clock.now,
      initTimeoutMs: AMPLE,
      liveSignalTimeoutMs: AMPLE,
      acquireLock,
      onQueryCreated: (query, _spec, index) => {
        if (index === 0) query.holdModels();
      },
    });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    return { h, clock };
  }

  /**
   * Start resume-1, wait until FIRST_IN_FLIGHT says it is under way, then ask
   * again; resolves once the second start says it is waiting (or has already
   * answered). ORDER records which answer came first.
   */
  async function secondWhileFirstInFlight(
    h: Harness,
    firstInFlight: () => Promise<unknown>,
  ): Promise<{ first: Promise<shimv1.StartSessionResponse>; second: Promise<shimv1.StartSessionResponse>; order: string[]; mark: number }> {
    const order: string[] = [];
    const first = h.engine.startSession(resumeRequest("resume-1"));
    void first.then(
      () => order.push("first"),
      () => order.push("first"),
    );
    await firstInFlight();
    const mark = logSinkMark();
    const second = h.engine.startSession(resumeRequest("resume-1"));
    void second.then(() => order.push("second"));
    // THE SECOND IS WAITING, or it answered beside the first, which is the
    // defect each case then names by its own assertion.
    await Promise.race([untilLogged(mark, (records) => records.some((record) => record.message === WAITS)), second]);
    return { first, second, order, mark };
  }

  /** Let a start's query open the session: its init, then its held live signal. */
  function openOn(query: ScriptedQuery): void {
    query.emit(initMessage({ sessionId: "resume-1" }));
    query.releaseModels();
  }

  /**
   * Open the second start's own query. It is the session's first query when
   * the first start never made one, which holds its live signal like any
   * first query; releasing a query that holds none is a no-op.
   */
  async function openSecond(h: Harness, index: number): Promise<void> {
    openOn((await untilQuery(h, index)).query);
  }

  /**
   * The ways the first start settles: it opens the session, the vendor
   * refuses its opening, or its session claim throws. Each says how to see
   * it in flight, how to settle it, and which query the second's own start
   * opens when it runs one.
   */
  const settlements = [
    {
      how: "started",
      lock: () => ({ acquire: kernelSessionLock().acquire, first: (h: Harness) => untilQuery(h, 0), breakIt: () => undefined }),
      settle: async (h: Harness): Promise<void> => {
        openOn((await untilQuery(h, 0)).query);
      },
      secondQuery: undefined,
    },
    {
      how: "refused",
      lock: () => ({ acquire: kernelSessionLock().acquire, first: (h: Harness) => untilQuery(h, 0), breakIt: () => undefined }),
      settle: async (h: Harness): Promise<void> => {
        (await untilQuery(h, 0)).query.emit(errorResultMessage());
      },
      secondQuery: 1,
    },
    {
      how: "failed",
      lock: () => {
        const claim = breakableFirstClaim();
        return { acquire: claim.acquire, first: () => claim.asked, breakIt: claim.breakIt };
      },
      settle: (): Promise<void> => Promise.resolve(),
      secondQuery: 0,
    },
  ] as const;

  /** Run the scenario for one settlement, to both answers. */
  async function bothAnswers(row: (typeof settlements)[number]): Promise<{
    h: Harness;
    first: PromiseSettledResult<shimv1.StartSessionResponse>;
    second: shimv1.StartSessionResponse;
    order: string[];
    mark: number;
  }> {
    const lock = row.lock();
    const { h, clock } = inFlightHarness(lock.acquire);
    const { first, second, order, mark } = await secondWhileFirstInFlight(h, () => lock.first(h));
    clock.now += HELD_MS;
    lock.breakIt();
    await row.settle(h);
    const firstSettled = (await Promise.allSettled([first]))[0];
    if (row.secondQuery !== undefined) await openSecond(h, row.secondQuery);
    return { h, first: firstSettled, second: await second, order, mark };
  }

  it("answers the second StartSession only after the first has settled", async () => {
    // Arrange, Act
    const { order } = await bothAnswers(settlements[0]);

    // Assert
    expect(order).toEqual(["first", "second"]);
  });

  it("answers the second StartSession already_started when the first opened the session", async () => {
    // Arrange, Act
    const { second } = await bothAnswers(settlements[0]);

    // Assert: never conversation_owned, which named an owner that did not exist.
    expect(failureCause(second)).toBe("alreadyStarted");
  });

  it.each([settlements[1], settlements[2]])("runs the second StartSession's own start, which opens the session, when the first $how", async (row) => {
    // Arrange, Act
    const { second } = await bothAnswers(row);

    // Assert
    expect(second.result.case).toBe("success");
  });

  it.each([
    { row: settlements[0], claims: ["resume-1"] },
    { row: settlements[1], claims: ["resume-1", "resume-1"] },
  ])("never claims the session lock while its own first start holds it, when the first $row.how", async ({ row, claims }) => {
    // Arrange
    const lock = kernelSessionLock();
    const { h, clock } = inFlightHarness(lock.acquire);
    const { first, second } = await secondWhileFirstInFlight(h, () => untilQuery(h, 0));

    // Act
    clock.now += HELD_MS;
    await row.settle(h);
    await first;
    if (row.secondQuery !== undefined) await openSecond(h, row.secondQuery);
    await second;

    // Assert
    expect({ claims: lock.claims, overlaps: lock.overlaps }).toEqual({ claims, overlaps: [] });
  });

  it("still answers conversation_owned when another process holds the session lock", async () => {
    // Arrange
    const lock = kernelSessionLock(["resume-1"]);
    const { h } = inFlightHarness(lock.acquire);

    // Act
    const response = await h.engine.startSession(resumeRequest("resume-1"));

    // Assert
    expect(failureCause(response)).toBe("conversationOwned");
  });

  it("records the wait's beginning at INFO, naming the start that waits", async () => {
    // Arrange, Act
    const { mark } = await bothAnswers(settlements[0]);

    // Assert
    const record = logRecordsSince(mark).find((entry) => entry.message === WAITS);
    expect({ level: record?.level, source: record?.context.source, asked: record?.context.asked_vendor_session_id }).toEqual({
      level: "info",
      source: "resume",
      asked: "resume-1",
    });
  });

  it.each(settlements)("records the wait's end at INFO, with how long it waited, when the first $how", async (row) => {
    // Arrange, Act
    const { mark } = await bothAnswers(row);

    // Assert
    const record = logRecordsSince(mark).find((entry) => entry.message === waitedOut(row.how));
    expect({
      level: record?.level,
      waited_ms: record?.context.waited_ms,
      earlier_start: record?.context.earlier_start,
      asked: record?.context.asked_vendor_session_id,
    }).toEqual({ level: "info", waited_ms: HELD_MS, earlier_start: row.how, asked: "resume-1" });
  });
});

/**
 * A START THE VENDOR OPENED AND THEN REFUSED.
 *
 * GROUNDED, 2026-09-13: a `SessionStart:resume` hook that cannot run
 * (`powershell` is not on this box's PATH) blocked the opening of every boot in
 * one workspace. The query was already live, so the hook message went through
 * the converter and landed rows under the producer this attempt had just named
 * — and the abandonment path then tried to UN-NAME it, which the writer refuses
 * outright. The refusal escaped `StartSession` as an unhandled `Internal`, on
 * both the boot's start and the one a cold-gate answer re-opens with.
 */
describe("a start REFUSED after the vendor already wrote rows", () => {
  /**
   * HOLD THE LIVE SIGNAL ON THE FIRST QUERY ONLY.
   *
   * A start settles on one answered control round-trip, so a scripted query
   * that answers it would settle these starts before the blocking hook could —
   * and the subject here is what happens AFTER a hook refuses one. The RETRY's
   * query must still answer, or there is no successful retry to assert.
   */
  const holdFirstStart = {
    onQueryCreated: (query: ScriptedQuery, _spec: QuerySpec, index: number): void => {
      if (index === 0) query.holdModels();
    },
  };

  /** A fold that records one row for the very message that blocks the start. */
  function writesOnTheBlockingHook(h: Harness): void {
    h.fold.entriesFor = (message) =>
      message.type === "system" ? [foldEntry({ kind: "session_update", update: create(conversationv1.SessionUpdateSchema, {}) }, "hook")] : [];
  }

  /** Start fresh, let the vendor open, then have a hook block the opening. */
  async function refusedAfterWriting(h: Harness): Promise<shimv1.StartSessionResponse> {
    writesOnTheBlockingHook(h);
    const pending = h.engine.startSession(freshRequest());
    (await untilQuery(h, 0)).query.emit(hookResponse({ outcome: "error", output: "not today" }));
    return pending;
  }

  it("answers the typed refusal instead of throwing the writer's un-naming refusal", async () => {
    const h = harness(holdFirstStart);

    expect(failureCause(await refusedAfterWriting(h))).toBe("vendorStartFailed");
  });

  it("KEEPS the writer named, because rows already carry the name", async () => {
    const h = harness(holdFirstStart);

    await refusedAfterWriting(h);

    expect(h.persistence.producer).toBe(freshSessionId(h.queries[0].spec));
  });

  it("KEEPS the identity file, because the rows are on the book it names", async () => {
    const h = harness(holdFirstStart);

    await refusedAfterWriting(h);

    expect(existsSync(agentIdPath(h.stateDir, workspaceLockKey(h.cwd)))).toBe(true);
  });

  it("a retry reuses the identity the refused start recorded under", async () => {
    // Minting a second id would key the retry's rows to a book the first
    // attempt's rows are not on, splitting one conversation in two.
    const h = harness(holdFirstStart);
    await refusedAfterWriting(h);
    const recorded = freshSessionId(h.queries[0].spec);

    const pending = h.engine.startSession(freshRequest());
    const retry = await untilQuery(h, 1);
    retry.query.emit(initMessage({ sessionId: freshSessionId(retry.spec) }));
    await pending;

    expect(freshSessionId(retry.spec)).toBe(recorded);
  });

  it("the retry succeeds, rather than hitting the re-key guard", async () => {
    const h = harness(holdFirstStart);
    await refusedAfterWriting(h);

    const pending = h.engine.startSession(freshRequest());
    const retry = await untilQuery(h, 1);
    retry.query.emit(initMessage({ sessionId: freshSessionId(retry.spec) }));

    expect((await pending).result.case).toBe("success");
  });

  it("answers the typed refusal on a RESUME whose hook blocks the opening", async () => {
    // The live case: a resumed workspace, blocked on every boot.
    const h = harness({ nowMs: 1_000_100, ...holdFirstStart });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    writesOnTheBlockingHook(h);

    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(hookResponse({ outcome: "error", output: "not today" }));

    expect(failureCause(await pending)).toBe("vendorStartFailed");
  });

  it("answers the typed refusal on the start a COLD-GATE answer re-opens with", async () => {
    // The second live case: the owner answered the gate with `clear`, and the
    // un-naming refusal came back through AnswerColdGate's transport.
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000, ...holdFirstStart });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    writesOnTheBlockingHook(h);
    const clear = create(conversationv1.SessionColdRemediationSchema, {
      remediation: { case: "clear", value: create(conversationv1.SessionColdClearSchema, {}) },
    });

    const pending = h.engine.startSession(resumeRequest("resume-1", clear));
    (await untilQuery(h, 0)).query.emit(hookResponse({ outcome: "error", output: "not today" }));

    expect(failureCause(await pending)).toBe("vendorStartFailed");
  });
});

describe("StartSession, resume", () => {
  describe("waiting for pending MCP servers", () => {
    /** Statuses the scripted query answers one read at a time; the last repeats. */
    function scripted(...reads: McpServerStatusLike[][]): (query: { mcpServerStatus: () => Promise<McpServerStatusLike[]> }) => void {
      return (query) => {
        query.mcpServerStatus = async () => (reads.length > 1 ? (reads.shift() ?? []) : (reads[0] ?? []));
      };
    }
    const pendingDocs = { name: "claude.ai Docs", status: "pending", scope: "claudeai" } as McpServerStatusLike;
    const connectedDocs = { name: "claude.ai Docs", status: "connected", scope: "claudeai" } as McpServerStatusLike;

    it("holds a RESUME's start until the pending server connects", async () => {
      // Arrange.
      const slept: number[] = [];
      const h = harness({
        mcpSettleSleep: async (ms) => void slept.push(ms),
        onQueryCreated: scripted([pendingDocs], [pendingDocs], [connectedDocs]),
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

      // Act.
      const pending = h.engine.startSession(resumeRequest("resume-1"));
      (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
      const response = await pending;

      // Assert.
      expect(response.result.case).toBe("success");
      expect(slept).toHaveLength(2);
    });

    it("does not hold a FRESH start for a pending server", async () => {
      // Arrange.
      const slept: number[] = [];
      const h = harness({ mcpSettleSleep: async (ms) => void slept.push(ms), onQueryCreated: scripted([pendingDocs]) });

      // Act.
      const response = await started(h);

      // Assert.
      expect(response.result.case).toBe("success");
      expect(slept).toEqual([]);
    });

    it("does not hold a RESUME's start under --fake, whose pending server never connects", async () => {
      // Arrange.
      const slept: number[] = [];
      const h = harness({
        mcpSettleSleep: async (ms) => void slept.push(ms),
        skipMcpSettle: true,
        onQueryCreated: scripted([pendingDocs]),
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

      // Act.
      const pending = h.engine.startSession(resumeRequest("resume-1"));
      (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
      const response = await pending;

      // Assert.
      expect(response.result.case).toBe("success");
      expect(slept).toEqual([]);
    });

    it("starts a RESUME anyway, stating the bound at error, when a server never connects", async () => {
      // Arrange.
      let now = 1_000_100;
      const h = harness({
        clock: () => now,
        mcpSettleSleep: async (ms) => void (now += ms),
        onQueryCreated: scripted([pendingDocs]),
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
      const before = logSinkMark();

      // Act.
      const pending = h.engine.startSession(resumeRequest("resume-1"));
      (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
      const response = await pending;

      // Assert.
      expect(response.result.case).toBe("success");
      expect(
        logRecordsSince(before)
          .filter((r) => r.level === "error" && String(r.message).includes("still pending at the bound"))
          .map((r) => r.context.pending),
      ).toEqual(["claude.ai Docs"]);
    });
  });

  it("refuses an id with no transcript in this workspace", async () => {
    const h = harness();

    expect(failureCause(await h.engine.startSession(resumeRequest("nope")))).toBe("unknownSession");
  });

  it("REFUSES a lapsed resume with its cost, before a token is spent", async () => {
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    expect(failureCause(await h.engine.startSession(resumeRequest("resume-1")))).toBe("cold");
  });

  it("states the context the refusal is protecting", async () => {
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    const response = await h.engine.startSession(resumeRequest("resume-1"));
    const failure = response.result.case === "failure" ? response.result.value : undefined;
    expect(failure?.cause.case === "cold" ? failure.cause.value.contextTokens : undefined).toBe(
      BigInt(FIXTURE_CONTEXT_TOKENS),
    );
  });

  it("CONTINUES a lapsed resume whose context is under the cold-gate floor, without asking", async () => {
    // OWNER RULING, 2026-09-13 (raised 2026-10-14): at or under 150,000 tokens the cold read is not worth
    // a gate, so the session continues automatically however long the lapse.
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [smallAssistantLine()]);

    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));

    expect((await pending).result.case).toBe("success");
  });

  it("does not create a query for a refused cold resume", async () => {
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    await h.engine.startSession(resumeRequest("resume-1"));

    expect(h.queries).toHaveLength(0);
  });

  it("REFUSES a resume judged later than its cache window, though the transcript is warm by the clock", async () => {
    // Arrange: the transcript is seconds old by the engine's clock, and the
    // gate is told to judge it ten minutes later.
    const h = harness({ nowMs: 1_000_100, coldGateLaterMs: 10 * 60 * 1000 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    // Act + Assert
    expect(failureCause(await h.engine.startSession(resumeRequest("resume-1")))).toBe("cold");
  });

  it("PROCEEDS on a warm resume", async () => {
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));

    expect((await pending).result.case).toBe("success");
  });

  it("does NOT declare the AgentId minted here, because an earlier session may have written under it", async () => {
    // Arrange.
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    // Act.
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    // Assert. Claiming absence here would serve an empty opening page over a
    // book that holds the whole conversation.
    expect(h.persistence.mintedAgents).toEqual([]);
  });

  it("binds resume, not fresh", async () => {
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    expect(h.queries[0]?.spec.binding).toEqual({ kind: "resume", resumeSessionId: "resume-1" });
  });

  it("repairs a transcript holding an empty errored tool result before the vendor reads it", async () => {
    // Arrange.
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine(), emptyErrorResultLine()]);

    // Act.
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    const { query } = await untilQuery(h, 0);
    const read = readFileSync(transcriptPath(h.configDir, h.cwd, "resume-1"), "utf8");
    query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    // Assert.
    expect(read).toContain(DENIED_WITHOUT_REASON);
  });

  it("carries the transcript's backup with the repair a resume makes", async () => {
    // Arrange.
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine(), emptyErrorResultLine()]);
    const backup = backupPath(h.stateDir, workspaceLockKey(h.cwd), "resume-1");
    mkdirSync(path.dirname(backup), { recursive: true });
    writeFileSync(backup, readFileSync(transcriptPath(h.configDir, h.cwd, "resume-1")));

    // Act.
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    const { query } = await untilQuery(h, 0);
    const read = readFileSync(backup, "utf8");
    query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    // Assert.
    expect(read).toContain(DENIED_WITHOUT_REASON);
  });

  it("a resume MARKED as a rebind files rows under the RESUMED conversation's book", async () => {
    // Arrange. The workspace's persisted book is another conversation's; the
    // user chose `resume-1` through BindWorkspaceSession.
    const h = harness({ nowMs: 1_000_100 });
    persistIdentity(h, "a-previous-conversation");
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    // Act.
    const pending = h.engine.startSession(resumeRequest("resume-1", undefined, { rebind: true }));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    // Assert. The producer IS the book every row of this session lands on,
    // and the daemon reads history under exactly that name.
    expect(h.persistence.producer).toBe("resume-1");
  });

  it("an UNMARKED resume keeps the persisted book, so a restart cannot orphan its rows", async () => {
    // Arrange. Identical to the rebind case but for the missing marker.
    const h = harness({ nowMs: 1_000_100 });
    persistIdentity(h, "a-previous-conversation");
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    // Act.
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    // Assert.
    expect(h.persistence.producer).toBe("a-previous-conversation");
  });

  it("RECOVERS the model the conversation was last running under", async () => {
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1", model: "claude-opus-5" }));
    await pending;

    expect(h.queries[0]?.spec.model).toBe("claude-opus-5");
  });

  it("RESUMES on the model the workspace names, over the transcript's last", async () => {
    // Arrange: the conversation last answered on claude-opus-5, and the user
    // has since switched the workspace to haiku without prompting on it.
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    // Act
    const pending = h.engine.startSession(resumeRequest("resume-1", undefined, { model: "haiku" }));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    const response = await pending;

    // Assert
    expect([
      h.queries[0]?.spec.model,
      response.result.case === "success" ? response.result.value.session?.effectiveModel?.name : undefined,
    ]).toEqual(["haiku", "haiku"]);
  });

  it("never judges the workspace's named model a cold model switch", async () => {
    // Arrange: a warm transcript above the cold-gate floor, last answered on
    // another model than the one the resume names.
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    // Act
    const pending = h.engine.startSession(resumeRequest("resume-1", undefined, { model: "haiku" }));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));

    // Assert
    expect((await pending).result.case).toBe("success");
  });

  it("still REFUSES a lapsed resume that names the workspace's model", async () => {
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    expect(failureCause(await h.engine.startSession(resumeRequest("resume-1", undefined, { model: "haiku" })))).toBe(
      "cold",
    );
  });

  it("never resumes on the synthetic marker the CLI wrote for a refused request", async () => {
    // Arrange: a real answer, then the CLI's own notice for a refused request.
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [
      assistantLine(),
      assistantLine({
        uuid: "u-2",
        isApiErrorMessage: true,
        message: { model: "<synthetic>", usage: { input_tokens: 0, cache_read_input_tokens: 0 } },
      }),
    ]);

    // Act
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1", model: "claude-opus-5" }));
    await pending;

    // Assert: the conversation's last REAL model, never the marker.
    expect(h.queries[0]?.spec.model).toBe("claude-opus-5");
  });

  it.each([
    {
      name: "starts a resume in the mode the daemon states, whatever the transcript says",
      stated: create(conversationv1.AgentPermissionModeSchema, {
        mode: { case: "acceptEdits", value: create(conversationv1.AgentPermissionModeAcceptEditsSchema, {}) },
      }),
      want: "acceptEdits",
    },
    { name: "starts a resume that states no mode in auto, never in the transcript's", stated: undefined, want: "auto" },
  ])("$name", async ({ stated, want }) => {
    // Arrange
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [{ type: "user", permissionMode: "plan", uuid: "u-0" }, assistantLine()]);

    // Act
    const pending = h.engine.startSession(
      resumeRequest("resume-1", undefined, stated === undefined ? {} : { permissionMode: stated }),
    );
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    // Assert
    expect(h.queries[0]?.spec.permissionMode).toBe(want);
  });

  it("keeps a parked conversation warm in that conversation's mode, taking no tools", async () => {
    // Arrange
    const h = harness({
      nowMs: 1_000_100,
      onQueryCreated: (query, _spec, index) => {
        if (index !== 1) return;
        query.emit(initMessage({ model: "claude-opus-5" }));
        query.emit(resultMessage());
      },
    });
    writeTranscript(h.configDir, h.cwd, "parked-1", [
      { type: "user", permissionMode: "acceptEdits", uuid: "u-0", parentUuid: null, message: { role: "user", content: "hi" } },
      assistantLine({ parentUuid: "u-0", sessionId: "parked-1" }),
    ]);
    await started(h);

    // Act
    await h.engine.sendKeepalive(
      create(shimv1.SendKeepaliveRequestSchema, {
        parked: create(shimv1.SendKeepaliveParkedSchema, { vendorSessionId: "parked-1", profile: agentProfile() }),
      }),
    );

    // Assert
    const spec = h.queries[1]?.spec;
    const gated = await spec?.canUseTool("Bash", {}, { signal: new AbortController().signal } as never);
    expect([spec?.permissionMode, spec?.refuseTools, gated?.behavior]).toEqual([
      "acceptEdits",
      "a keep-alive takes no tools",
      "deny",
    ]);
  });

  it("pays for the read when the caller says pay", async () => {
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    const pay = create(conversationv1.SessionColdRemediationSchema, {
      remediation: { case: "pay", value: create(conversationv1.SessionColdPaySchema, {}) },
    });
    const pending = h.engine.startSession(resumeRequest("resume-1", pay));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));

    expect((await pending).result.case).toBe("success");
  });

  it("CLEAR binds a newly minted vendor session id — no API call, context discarded", async () => {
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    const clear = create(conversationv1.SessionColdRemediationSchema, {
      remediation: { case: "clear", value: create(conversationv1.SessionColdClearSchema, {}) },
    });
    const pending = h.engine.startSession(resumeRequest("resume-1", clear));
    const first = await untilQuery(h, 0);
    const binding = first.spec.binding;
    first.query.emit(initMessage({ sessionId: binding.kind === "fresh" ? binding.sessionId : "" }));
    await pending;

    expect(binding.kind).toBe("fresh");
  });

  it("CLEAR does not resume the old transcript", async () => {
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    const clear = create(conversationv1.SessionColdRemediationSchema, {
      remediation: { case: "clear", value: create(conversationv1.SessionColdClearSchema, {}) },
    });
    const pending = h.engine.startSession(resumeRequest("resume-1", clear));
    const first = await untilQuery(h, 0);
    const binding = first.spec.binding;
    first.query.emit(initMessage({ sessionId: binding.kind === "fresh" ? binding.sessionId : "" }));
    await pending;

    expect(binding.kind === "fresh" ? binding.sessionId : "").not.toBe("resume-1");
  });
});

describe("the vendor's own facts", () => {
  it("pushes the model the vendor reported", async () => {
    const h = harness();
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    await started(h);
    const seen: string[] = [];
    for (let index = 0; index < 4; index++) {
      const step = await stream.next();
      if (step.done === true) break;
      seen.push(step.value.update.case ?? "");
    }

    expect(seen).toContain("modelChanged");
  });

  it("does NOT rotate to conversation_reset's new_conversation_id", async () => {
    // EVIDENCE, from the real /clear capture: `new_conversation_id` is a uuid
    // NOTHING later uses -- no transcript is written under it, no init
    // announces it, no resume takes it. Publishing it as the new identity would
    // name an id that does not exist and hand the daemon a dead resume handle.
    const h = harness();
    const response = await started(h);
    const original =
      response.result.case === "success" ? (response.result.value.session?.vendorSessionId ?? "") : "";
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();

    await h.engine.onSdkMessage({
      type: "conversation_reset",
      new_conversation_id: "an-id-nothing-uses",
      uuid: "00000000-0000-4000-8000-000000000009",
      session_id: original,
    } as never);
    // A rotation would be pushed synchronously with the message; the init that
    // follows is what carries the real one.
    await h.engine.onSdkMessage(initMessage({ sessionId: "the-id-the-session-moved-to" }));

    const seen: string[] = [];
    for (let index = 0; index < 6; index++) {
      const step = await stream.next();
      if (step.done === true) break;
      const update = step.value.update;
      if (update.case !== "identityRotated") continue;
      seen.push(update.value.vendorSessionId);
      break;
    }
    expect(seen).not.toContain("an-id-nothing-uses");
  });

  it("rotates to the id the post-reset init announces", async () => {
    const h = harness();
    const response = await started(h);
    const original =
      response.result.case === "success" ? (response.result.value.session?.vendorSessionId ?? "") : "";
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();

    await h.engine.onSdkMessage({
      type: "conversation_reset",
      new_conversation_id: "an-id-nothing-uses",
      uuid: "00000000-0000-4000-8000-000000000009",
      session_id: original,
    } as never);
    await h.engine.onSdkMessage(initMessage({ sessionId: "the-id-the-session-moved-to" }));
    // The rotation writes the link files, so the push lands a tick later.
    await new Promise((resolve) => setImmediate(resolve));

    let rotatedTo = "";
    for (let index = 0; index < 16; index++) {
      const step = await stream.next();
      if (step.done === true) break;
      const update = step.value.update;
      if (update.case !== "identityRotated") continue;
      rotatedTo = update.value.vendorSessionId;
      break;
    }
    expect(rotatedTo).toBe("the-id-the-session-moved-to");
  });

  it("ROTATES the vendor id on a conversation reset while keeping the AgentId", async () => {
    const h = harness();
    const response = await started(h);
    const original =
      response.result.case === "success" ? (response.result.value.session?.vendorSessionId ?? "") : "";

    await h.engine.onSdkMessage({
      type: "conversation_reset",
      new_conversation_id: "rotated-2",
      uuid: "00000000-0000-4000-8000-000000000009",
      session_id: original,
    } as never);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-after-reset" }),
        said: textSaid("after the reset"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );

    // THE BOOK DID NOT MOVE: the turn after the reset is filed under the
    // original AgentId.
    const books = new Set(
      [...h.persistence.durable, ...h.persistence.buffered].map((entry) => entry.agentId?.value),
    );
    expect([...books]).toEqual([mainAgentId(original).value]);
  });

  it("CONCLUDES the open turn with a failure terminal when the query dies", async () => {
    // query_died is a SESSION fact; a consumer watching the AGENT -- the one
    // actually waiting on the turn -- would otherwise see its stream simply
    // stop producing, unable to tell a dead query from a slow one.
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );

    h.queries[0]?.query.end();
    await new Promise((resolve) => setImmediate(resolve));

    const terminal = h.persistence.buffered.find(
      (entry) => entry.item.kind === "frame" && entry.item.frame.result.case === "failure",
    );
    expect(terminal).toBeDefined();
  });

  it("writes NO terminal when the query dies between turns", async () => {
    // A session that lost its query with nothing open has no turn to conclude.
    const h = harness();
    await started(h);

    h.queries[0]?.query.end();
    await new Promise((resolve) => setImmediate(resolve));

    const terminal = h.persistence.buffered.find(
      (entry) => entry.item.kind === "frame" && entry.item.frame.result.case === "failure",
    );
    expect(terminal).toBeUndefined();
  });

  it("reports the query's death as an unexpected EOF", async () => {
    const h = harness();
    await started(h);
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    h.queries[0]?.query.end();

    const seen: string[] = [];
    for (let index = 0; index < 12 && !seen.includes("queryDied"); index++) {
      const step = await stream.next();
      if (step.done === true) break;
      seen.push(step.value.update.case ?? "");
    }
    expect(seen).toContain("queryDied");
  });
});

describe("the fold's calls at a query's end", () => {
  it("lets the fold go of everything when the query dies", async () => {
    // Arrange: nothing the dead query announced can settle any more.
    const h = harness();
    await started(h);

    // Act
    h.queries[0]?.query.end();
    await new Promise((resolve) => setImmediate(resolve));

    // Assert
    expect(h.fold.queryEnds).toEqual(["the vendor query died: the vendor query ended without being asked to"]);
  });

  it("lets the fold go of everything when the query is replaced", async () => {
    // Arrange: the keep-alive rewind replaces the query before the next prompt.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-assistant-uuid")]);
    await keepaliveTurn(h, []);

    // Act
    await realPrompt(h, "turn-1");

    // Assert
    expect(h.fold.queryEnds).toEqual(["the query was replaced"]);
  });

  it("has the fold summarize the hook records it dropped when the session stands down", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    expect(h.fold.droppedHookReports).toEqual(["the session stood down: KillSession"]);
  });
});

/** Let pending microtasks and I/O settle, up to a bound, until `done` holds. */
async function settledUntil(done: () => boolean): Promise<void> {
  for (let index = 0; index < 1_000 && !done(); index++) {
    await new Promise((resolve) => setImmediate(resolve));
  }
}

describe("the store writer's backpressure", () => {
  it("does not read the next vendor message while the writer's backlog is past its mark", async () => {
    // Arrange. The writer reports a backlog episode that has not drained.
    const h = harness();
    await started(h);
    // The start's own init message has passed its backpressure wait first.
    await settledUntil(() => h.persistence.writableWaits >= 1);
    let drained: () => void = () => undefined;
    h.persistence.backlog = new Promise<void>((resolve) => {
      drained = resolve;
    });
    const query = (await untilQuery(h, 0)).query;

    // Act.
    query.emit(hookResponse({ uuid: "00000000-0000-4000-8000-00000000000a" }));
    query.emit(hookResponse({ uuid: "00000000-0000-4000-8000-00000000000b" }));
    await settledUntil(() => h.fold.seen.length >= 2);
    await settledUntil(() => false);

    // Assert. The first was folded; the second waits for the backlog.
    expect(h.fold.seen).toHaveLength(2);
    drained();
  });

  it("reads the next vendor message once the backlog drains", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    // The start's own init message has passed its backpressure wait first.
    await settledUntil(() => h.persistence.writableWaits >= 1);
    let drained: () => void = () => undefined;
    h.persistence.backlog = new Promise<void>((resolve) => {
      drained = resolve;
    });
    const query = (await untilQuery(h, 0)).query;
    query.emit(hookResponse({ uuid: "00000000-0000-4000-8000-00000000000a" }));
    query.emit(hookResponse({ uuid: "00000000-0000-4000-8000-00000000000b" }));
    await settledUntil(() => h.fold.seen.length >= 2);

    // Act.
    drained();
    await settledUntil(() => h.fold.seen.length >= 3);

    // Assert.
    expect(h.fold.seen).toHaveLength(3);
  });
});

describe("the vendor stream's cadence", () => {
  it("records a long wait on the vendor for the next message", async () => {
    // Arrange. The init message has been folded; the loop is waiting.
    const clock = { now: 1_000_000 };
    const h = harness({ clock: () => clock.now });
    await started(h);
    const query = (await untilQuery(h, 0)).query;
    await settledUntil(() => h.fold.seen.length >= 1);
    clock.now += 450;
    const before = logSinkMark();

    // Act.
    query.emit(hookResponse({ uuid: "00000000-0000-4000-8000-00000000000a" }));
    await settledUntil(() => h.fold.seen.length >= 2);

    // Assert.
    const records = logRecordsSince(before).filter((record) => record.operation === "shim.engine.vendor_cadence");
    expect(records.map((record) => record.context)).toEqual([expect.objectContaining({ waited_ms: 450 })]);
  });
});

describe("the turn loop", () => {
  it("hands the fold every SDK message", async () => {
    const h = harness();
    await started(h);

    expect(h.fold.seen.map((message) => message.type)).toEqual(["system"]);
  });

  it("tells the fold which turn is open", async () => {
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    h.queries[0]?.query.emit(answering(h, resultMessage()));
    await new Promise((resolve) => setImmediate(resolve));

    expect(h.fold.contexts.at(-1)?.turnId?.value).toBe("turn-1");
  });

  it("CLOSES the turn on the fold's turnEnded", async () => {
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    h.queries[0]?.query.emit(answering(h, resultMessage()));
    await new Promise((resolve) => setImmediate(resolve));

    // A second StartTurn now succeeds, which is only true if the first closed.
    const second = await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-2" }),
        said: textSaid("again"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    expect(second.result.case).toBe("success");
  });

  it("pushes context usage at the turn's end", async () => {
    const h = harness();
    await started(h);
    const before = h.queries[0]?.query.calls.filter((call) => call === "getContextUsage").length ?? 0;
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    h.queries[0]?.query.emit(answering(h, resultMessage()));
    await new Promise((resolve) => setImmediate(resolve));

    const after = h.queries[0]?.query.calls.filter((call) => call === "getContextUsage").length ?? 0;
    expect(after).toBeGreaterThan(before);
  });

  it("re-probes mcp server health at the turn's end", async () => {
    // Same reason: a server going down between turns is invisible otherwise.
    const h = harness();
    await started(h);
    const before = h.queries[0]?.query.calls.filter((call) => call === "mcpServerStatus").length ?? 0;
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    h.queries[0]?.query.emit(answering(h, resultMessage()));
    await new Promise((resolve) => setImmediate(resolve));

    const after = h.queries[0]?.query.calls.filter((call) => call === "mcpServerStatus").length ?? 0;
    expect(after).toBeGreaterThan(before);
  });
});

/**
 * A TURN THE VENDOR STARTED ON ITS OWN IS ADOPTED (owner ruling 2026-09-27).
 *
 * The vendor runs turns no StartTurn asked for -- a background subagent's
 * hand-back arriving makes the main Zettely. Those turns used to run with
 * no turn open, so their frames and terminal carried no turn id and nothing
 * downstream learned they ran. Each is now opened as a real turn under a
 * shim-minted id, announced by a `VENDOR_STARTED` prompt row.
 */
describe("a turn the vendor started on its own", () => {
  /** Every adoption row the engine wrote, in order. */
  const adoptions = (h: Harness): conversationv1.AgentPrompt[] =>
    h.persistence.buffered.flatMap((entry) =>
      entry.item.kind === "prompt" && entry.item.prompt.origin === conversationv1.PromptOrigin.VENDOR_STARTED
        ? [entry.item.prompt]
        : [],
    );

  /** A top-level stream event: a reply frame of the running turn. */
  const streamEvent = (uuid: string): SdkMessage =>
    ({ type: "stream_event", uuid, session_id: "s", parent_tool_use_id: null, event: { type: "message_start" } }) as never;

  /** An assistant frame of a subagent: it names the work it belongs to. */
  const subzettely = (uuid: string): SdkMessage =>
    ({ ...assistantMessage(uuid), parent_tool_use_id: "toolu_spawn" }) as never;

  /** A background task starting: detached work, which starts no turn. */
  const taskStarted = (uuid: string): SdkMessage =>
    ({
      type: "system",
      subtype: "task_started",
      task_id: "task-1",
      tool_use_id: "toolu_bg",
      description: "background",
      uuid,
      session_id: "s",
    }) as never;

  it.each([
    { name: "a top-level assistant reply", message: assistantMessage("m-1"), adopts: 1 },
    { name: "a top-level stream event", message: streamEvent("m-1"), adopts: 1 },
    { name: "a result with no reply before it", message: resultMessage("m-1"), adopts: 1 },
    { name: "a subagent's reply", message: subzettely("m-1"), adopts: 0 },
    { name: "a background task's start", message: taskStarted("m-1"), adopts: 0 },
    { name: "the vendor's init", message: initMessage(), adopts: 0 },
  ])("adopts a turn on $name with no turn open: $adopts", async ({ message, adopts }) => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    await h.engine.onSdkMessage(message);

    // Assert
    expect(adoptions(h)).toHaveLength(adopts);
  });

  /** The record place the adoption row was written with, if any. */
  const adoptionPlace = (h: Harness) =>
    h.persistence.buffered.find(
      (entry) =>
        entry.item.kind === "prompt" && entry.item.prompt.origin === conversationv1.PromptOrigin.VENDOR_STARTED,
    )?.recordPlace;

  /** A main-thread status record stamped at AT: no turn, but a vendor instant. */
  const stampedStatus = (uuid: string, at: string): SdkMessage =>
    ({ type: "system", subtype: "status", status: null, uuid, session_id: "s", timestamp: at }) as never;

  it("places the adoption row after the last main-thread record, on its last ordinal", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(stampedStatus("s-1", "2026-10-03T12:00:00.374Z"));

    // Act
    await h.engine.onSdkMessage(streamEvent("m-1"));

    // Assert
    expect(adoptionPlace(h)).toEqual({ atMs: Date.parse("2026-10-03T12:00:00.374Z"), ordinal: 0xffff_ffff });
  });

  it("does not lift the bound to the adopting message's own instant", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(stampedStatus("s-1", "2026-10-03T12:00:00.374Z"));

    // Act
    await h.engine.onSdkMessage({ ...assistantMessage("m-1"), timestamp: "2026-10-03T12:00:00.380Z" } as never);

    // Assert
    expect(adoptionPlace(h)?.atMs).toBe(Date.parse("2026-10-03T12:00:00.374Z"));
  });

  it("ignores a subagent's record when bounding the main thread", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(stampedStatus("s-1", "2026-10-03T12:00:00.374Z"));
    await h.engine.onSdkMessage({ ...subzettely("sub-1"), timestamp: "2026-10-03T12:00:09.000Z" } as never);

    // Act
    await h.engine.onSdkMessage(streamEvent("m-1"));

    // Assert
    expect(adoptionPlace(h)?.atMs).toBe(Date.parse("2026-10-03T12:00:00.374Z"));
  });

  it("leaves the adoption row to the observation clock before any main-thread record", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    await h.engine.onSdkMessage(streamEvent("m-1"));

    // Assert
    expect(adoptionPlace(h)).toBeUndefined();
  });

  it("writes the adoption row ahead of the rows the turn's first message produced", async () => {
    // Arrange
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) => [foldEntry({ kind: "frame", frame: create(conversationv1.AgentFrameSchema, {}) }, `row-${message.uuid}`)];

    // Act
    await h.engine.onSdkMessage(assistantMessage("first-reply"));

    // Assert
    expect(h.persistence.buffered.map((entry) => entry.item.kind)).toEqual(["prompt", "frame"]);
  });

  it("writes the adoption row with no words said", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    await h.engine.onSdkMessage(assistantMessage("first-reply"));

    // Assert
    expect(adoptions(h)[0]?.said?.content?.blocks).toEqual([]);
  });

  it("names the adopted turn to the fold for the turn's terminal", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(assistantMessage("reply"));

    // Act
    await h.engine.onSdkMessage(resultMessage("result"));

    // Assert
    const adopted = adoptions(h)[0]?.id?.value;
    expect([adopted?.startsWith("adopted-"), h.fold.contexts.at(-1)?.turnId?.value === adopted]).toEqual([true, true]);
  });

  it("leaves a StartTurn's own turn unadopted and named to the fold", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");

    // Act
    await h.engine.onSdkMessage(answering(h, assistantMessage("reply")));

    // Assert
    expect([adoptions(h).length, h.fold.contexts.at(-1)?.turnId?.value]).toEqual([0, "turn-1"]);
  });

  it("gives two consecutive vendor-started turns distinct ids", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(assistantMessage("first"));
    await h.engine.onSdkMessage(resultMessage("first-result"));

    // Act
    await h.engine.onSdkMessage(assistantMessage("second"));

    // Assert
    const [first, second] = adoptions(h).map((prompt) => prompt.id?.value);
    expect([adoptions(h).length, first === second]).toEqual([2, false]);
  });

  it("adopts nothing further on the running turn's later replies", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(assistantMessage("first"));

    // Act
    await h.engine.onSdkMessage(assistantMessage("second"));

    // Assert
    expect(adoptions(h)).toHaveLength(1);
  });

  it("accepts a StartTurn while the adopted turn runs (ruled 2026-09-28)", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(assistantMessage("reply"));

    // Act
    const response = await startDuring(h, "turn-1");

    // Assert
    expect(response.result.case).toBe("success");
  });

  it("delivers a StartTurn's prompt while the adopted turn runs, under a client uuid of its own", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    await h.engine.onSdkMessage(assistantMessage("reply"));

    // Act
    await startDuring(h, "turn-1");
    await new Promise((resolve) => setImmediate(resolve));

    // Assert
    expect(sends.map((send) => send.uuid)).toEqual([h.minted.at(-1)]);
  });

  it("frees the slot on the adopted turn's result", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(assistantMessage("reply"));
    await h.engine.onSdkMessage(resultMessage("result"));

    // Act
    const response = await startDuring(h, "turn-1");

    // Assert
    expect(response.result.case).toBe("success");
  });

  it("names the adopted turn as the turn in flight", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(assistantMessage("reply"));

    // Act
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    const failure = response.result.case === "failure" ? response.result.value : undefined;
    const adopted = adoptions(h)[0]?.id?.value;
    const inFlight = failure?.cause.case === "live" ? failure.cause.value.turnInFlight?.value : undefined;
    expect([adopted?.startsWith("adopted-"), inFlight === adopted]).toEqual([true, true]);
  });

  /** The SessionStarted a new WatchSession re-announces. */
  async function reannounced(h: Harness): Promise<conversationv1.SessionStarted | undefined> {
    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
    await iterator.next();
    const second = await nextPush(iterator);
    await iterator.return?.();
    return second.frame.case === "sessionStarted" ? second.frame.value : undefined;
  }

  it("re-announces the permission mode in force, not the one the session started in", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.setSessionPermissionMode(
      create(shimv1.SetSessionPermissionModeRequestSchema, {
        permissionMode: create(conversationv1.AgentPermissionModeSchema, {
          mode: { case: "acceptEdits", value: create(conversationv1.AgentPermissionModeAcceptEditsSchema, {}) },
        }),
      }),
    );

    // Act
    const announced = await reannounced(h);

    // Assert
    expect(announced?.permissionMode?.mode.case).toBe("acceptEdits");
  });

  it.each([
    {
      name: "a StartTurn's send waits behind the adopted turn",
      arrange: async (h: Harness) => {
        await h.engine.onSdkMessage(assistantMessage("reply"));
        await startDuring(h, "turn-1");
      },
      inFlight: (h: Harness) => adoptions(h)[0]?.id?.value,
      waiting: ["turn-1"],
    },
    {
      name: "the adopted turn runs alone",
      arrange: async (h: Harness) => {
        await h.engine.onSdkMessage(assistantMessage("reply"));
      },
      inFlight: (h: Harness) => adoptions(h)[0]?.id?.value,
      waiting: [],
    },
    {
      name: "the keep-alive holds the send slot beside the adopted turn",
      arrange: async (h: Harness) => {
        keepaliveNow(h);
        await new Promise((resolve) => setImmediate(resolve));
        await h.engine.onSdkMessage(assistantMessage("vendor-reply"));
      },
      inFlight: (h: Harness) => adoptions(h)[0]?.id?.value,
      waiting: [],
    },
    {
      name: "a StartTurn runs with no adopted turn",
      arrange: async (h: Harness) => {
        await startDuring(h, "turn-1");
      },
      inFlight: () => "turn-1",
      waiting: [],
    },
  ])("re-announces the turns waiting behind the turn in flight when $name", async ({ arrange, inFlight, waiting }) => {
    // Arrange
    const h = harness();
    await started(h);
    await arrange(h);

    // Act
    const start = await reannounced(h);

    // Assert
    expect({
      inFlight: start?.turnInFlight?.value,
      waiting: start?.turnsWaiting.map((turn) => turn.value),
    }).toEqual({ inFlight: inFlight(h), waiting });
  });

  /** A harness whose daemon turn `turn-1` runs, its reply carrying the send's uuid; answers that uuid. */
  async function runningTurn(h: Harness): Promise<string> {
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    await h.engine.onSdkMessage({ ...assistantMessage("turn-1-reply"), user_message_uuid: running } as SdkMessage);
    return running;
  }

  it("re-announces no prompt joining the turn in flight when none was sent to join it", async () => {
    // Arrange
    const h = harness();
    await runningTurn(h);

    // Act
    const start = await reannounced(h);

    // Assert
    expect({
      inFlight: start?.turnInFlight?.value,
      joining: start?.turnsJoining.map((turn) => turn.value),
    }).toEqual({ inFlight: "turn-1", joining: [] });
  });

  it("re-announces every prompt waiting to join the turn in flight, in the order they were sent", async () => {
    // Arrange
    const h = harness();
    await runningTurn(h);
    await sendJoin(h, "turn-2");
    await sendJoin(h, "turn-3");

    // Act
    const start = await reannounced(h);

    // Assert
    expect({
      inFlight: start?.turnInFlight?.value,
      joining: start?.turnsJoining.map((turn) => turn.value),
    }).toEqual({ inFlight: "turn-1", joining: ["turn-2", "turn-3"] });
  });

  it("re-announces no join once the vendor folded it into the turn in flight", async () => {
    // Arrange
    const h = harness();
    const running = await runningTurn(h);
    await sendJoin(h, "turn-2");
    const joined = h.minted.at(-1) ?? "";
    await h.engine.onSdkMessage({
      ...assistantMessage("folded-reply"),
      user_message_uuid: running,
      user_message_uuids: [running, joined],
    } as SdkMessage);

    // Act
    const start = await reannounced(h);

    // Assert
    expect(start?.turnsJoining.map((turn) => turn.value)).toEqual([]);
  });

  it("names the main agent in the opening and in every re-announcement, so an attaching daemon names it before routing live work", async () => {
    // Arrange
    const h = harness();
    const response = await started(h);
    const opening = response.result.case === "success" ? response.result.value.session : undefined;

    // Act
    const again = await reannounced(h);

    // Assert
    const main = opening?.mainAgent?.value;
    expect([main !== undefined && main !== "", again?.mainAgent?.value === main]).toEqual([true, true]);
  });

  it("re-announces the ask blocking the vendor, so an attaching daemon stands the gate", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const spec = h.queries[0]?.spec;
    if (spec === undefined) throw new Error("no query");
    void spec.canUseTool("Bash", {}, { signal: new AbortController().signal, toolUseID: "toolu_1", requestId: "r" });
    await Promise.resolve();

    // Act
    const start = await reannounced(h);

    // Assert
    expect(start?.openAsks.map((open) => [open.ask.case, open.ask.value?.id?.value])).toEqual([
      ["permission", "toolu_1"],
    ]);
  });

  it.each([
    { name: "a main-agent call still running", agent: "main", keepalive: false, want: [["toolu_bash", "start"]] },
    { name: "a subagent's call", agent: "sub", keepalive: false, want: [] },
    { name: "a keep-alive's call", agent: "main", keepalive: true, want: [] },
  ])("re-announces the open items of the turn in flight, stating $name accordingly", async ({ agent, keepalive, want }) => {
    // Arrange
    const h = harness();
    const response = await started(h);
    const main = response.result.case === "success" ? response.result.value.session?.mainAgent : undefined;
    if (main === undefined) throw new Error("no main agent");
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            {
              ...foldEntry(
                {
                  kind: "frame",
                  frame: create(conversationv1.AgentFrameSchema, {
                    result: {
                      case: "update",
                      value: create(conversationv1.AgentUpdateSchema, {
                        update: {
                          case: "activity",
                          value: create(conversationv1.AgentActivitySchema, {
                            activityId: { value: "toolu_bash" },
                            item: {
                              case: "bash",
                              value: create(conversationv1.AgentBashSchema, {
                                result: { case: "start", value: create(conversationv1.AgentBashStartSchema, {}) },
                              }),
                            },
                          }),
                        },
                      }),
                    },
                  }),
                },
                "bash",
              ),
              agentId: agent === "main" ? main : create(conversationv1.AgentIdSchema, { value: "toolu_spawn" }),
              keepalive,
              turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
            } as PersistEntry,
          ]
        : [];
    await realPrompt(h, "turn-1");
    await h.engine.onSdkMessage(answering(h, assistantMessage("00000000-0000-4000-8000-0000000000c1")));

    // Act
    const start = await reannounced(h);

    // Assert
    expect(
      start?.openActivity.map((open) => [
        open.activity?.activityId?.value,
        (open.activity?.item.value as { result?: { case?: string } } | undefined)?.result?.case,
      ]),
    ).toEqual(want);
  });

  it("charges a killed turn's stop result to the killed turn and adopts nothing", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await h.engine.killTurn(
      create(shimv1.KillTurnRequestSchema, { turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }) }),
    );

    // Act
    await h.engine.onSdkMessage(resultMessage("stopped-result"));

    // Assert
    expect([adoptions(h).length, h.fold.contexts.at(-1)?.turnId?.value]).toEqual([0, "turn-1"]);
  });

  it("records the adoption at INFO with the turn id, the cause and the vendor session", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const mark = logSinkMark();

    // Act
    await h.engine.onSdkMessage(assistantMessage("reply"));

    // Assert
    const record = logRecordsSince(mark).find((entry) => entry.message.startsWith("adopted a turn the vendor started"));
    expect({
      level: record?.level,
      turn: record?.context.turn_id,
      cause: typeof record?.context.cause,
      session: typeof record?.context.vendor_session_id,
    }).toEqual({ level: "info", turn: adoptions(h)[0]?.id?.value, cause: "string", session: "string" });
  });

  it("adopts a vendor turn beside the keep-alive as a served, untagged turn", async () => {
    // Arrange
    const h = harness();
    await started(h);
    keepaliveNow(h);
    await new Promise((resolve) => setImmediate(resolve));

    // Act
    await h.engine.onSdkMessage(assistantMessage("vendor-reply"));

    // Assert
    const row = h.persistence.buffered.find(
      (entry) => entry.item.kind === "prompt" && entry.item.prompt.origin === conversationv1.PromptOrigin.VENDOR_STARTED,
    );
    expect(row?.keepalive).toBe(false);
  });

  it("never adopts the turn the vendor runs to answer a stop the keep-alive's rewind caused", async () => {
    // Arrange: a keep-alive outstanding, then the old query's background
    // shell reported stopped (the ship-gns loop, 2026-10-02).
    const h = harness();
    await started(h);
    keepaliveNow(h);
    await new Promise((resolve) => setImmediate(resolve));
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_notification",
      task_id: "bujbjom65",
      status: "stopped",
      uuid: "notif-stop",
      session_id: "s",
    } as never);

    // Act
    await h.engine.onSdkMessage(assistantMessage("stop-reply"));

    // Assert
    expect(adoptions(h)).toHaveLength(0);
  });

  it("names the turn adopted beside the keep-alive to the fold for that turn's terminal", async () => {
    // Arrange
    const h = harness();
    await started(h);
    keepaliveNow(h);
    await new Promise((resolve) => setImmediate(resolve));
    await h.engine.onSdkMessage(assistantMessage("vendor-reply"));

    // Act
    await h.engine.onSdkMessage(resultMessage("vendor-result"));

    // Assert
    const adopted = adoptions(h)[0]?.id?.value;
    expect([adopted?.startsWith("adopted-"), h.fold.contexts.at(-1)?.turnId?.value === adopted]).toEqual([true, true]);
  });

  it("adopts the next vendor turn beside the keep-alive afresh once the first closed", async () => {
    // Arrange
    const h = harness();
    await started(h);
    keepaliveNow(h);
    await new Promise((resolve) => setImmediate(resolve));
    await h.engine.onSdkMessage(assistantMessage("vendor-reply"));
    await h.engine.onSdkMessage(resultMessage("vendor-result"));

    // Act
    await h.engine.onSdkMessage(assistantMessage("vendor-reply-2"));

    // Assert
    expect(adoptions(h)).toHaveLength(2);
  });
});

/**
 * A PROMPT SENT TO JOIN THE RUNNING TURN (`join_running_turn`, 2026-09-30).
 *
 * The prompt is pushed while the daemon's turn runs, and its row waits for the
 * vendor to decide its fate: folded into the running turn at a tool boundary,
 * or run as the vendor's next turn once the running turn leaves the slot.
 */
describe("a prompt joining the running turn", () => {
  /** Send `turnId` to join the running turn, and answer its client uuid. */
  async function join(h: Harness, turnId: string): Promise<string> {
    const response = await sendJoin(h, turnId);
    if (response.result.case !== "success") throw new Error(`the join was refused: ${response.result.case}`);
    return h.minted.at(-1) ?? "";
  }

  /** A frame answering `answers` in a turn that consumed every send in `all`. */
  const consumed = (message: SdkMessage, answers: string, all: string[]): SdkMessage =>
    ({ ...message, user_message_uuid: answers, user_message_uuids: all }) as SdkMessage;

  /** Every prompt row written, as [turn, folded_into], in order. */
  const promptRows = (h: Harness): [string, string | undefined][] =>
    [...h.persistence.durable, ...h.persistence.buffered].flatMap((entry) =>
      entry.item.kind === "prompt"
        ? [[entry.item.prompt.id?.value ?? "", entry.item.prompt.foldedInto?.value] as [string, string | undefined]]
        : [],
    );

  /** Every row written after the first, as its turn and kind, in order. */
  const rowsAfterStart = (h: Harness): string[] =>
    h.persistence.buffered.flatMap((entry) => {
      if (entry.item.kind === "prompt") return [`prompt:${entry.item.prompt.id?.value ?? ""}`];
      if (entry.item.kind === "frame" && entry.item.frame.result.case !== undefined) {
        return [`terminal:${entry.turn?.value ?? ""}`];
      }
      return [];
    });

  /** The turns a REFUSED keep-alive rewind named since `mark`, as [turn, kind, uuids]. */
  const refusedTurns = (mark: number): [string, string, string[]][] => {
    const record = logRecordsSince(mark).find((entry) => entry.message.startsWith("the keep-alive rewind is REFUSED"));
    const offending = (record?.context.offending ?? []) as { turn_id: string; kind: string; uuids: string[] }[];
    return offending.map((turn) => [turn.turn_id, turn.kind, turn.uuids]);
  };

  it("books an unfolded join into the rewind's span as its own turn's record", async () => {
    // Arrange: turn-1 anchors, the join runs after it and ends unanswered.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    await h.engine.onSdkMessage(consumed(assistantMessage("turn-1-reply"), running, [running]));
    const joined = await join(h, "turn-2");
    await h.engine.onSdkMessage(consumed(resultMessage("turn-1-result"), running, [running]));
    await h.engine.onSdkMessage(consumed(resultMessage("turn-2-result"), joined, [joined]));
    await keepaliveTurn(h, []);
    const mark = logSinkMark();

    // Act
    await keepaliveTurn(h, []);

    // Assert
    expect(refusedTurns(mark)).toEqual([["turn-2", "real", [joined]]]);
  });

  /** The transcript the vendor writes: the turn's records in file order, a fold as a queued_command attachment. */
  const writeFoldTranscript = (h: Harness, lines: Record<string, unknown>[]): void => {
    const sessionId = freshSessionId(h.queries[0]?.spec);
    writeTranscript(h.configDir, h.cwd, sessionId, lines);
  };
  const replyLine = (uuid: string): Record<string, unknown> => ({ type: "assistant", uuid });
  const foldLine = (joined: string): Record<string, unknown> => ({
    type: "attachment",
    uuid: `queued-${joined}`,
    attachment: { type: "queued_command", source_uuid: joined },
  });

  it("books a join folded before the anchor's reply into the span when its frame reports it first", async () => {
    // Arrange: the fold is reported by a frame, then the reply anchors; the transcript has the fold first.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const joined = await join(h, "turn-2");
    writeFoldTranscript(h, [foldLine(joined), replyLine("reply-1")]);
    await h.engine.onSdkMessage(consumed(assistantMessage("reply-1"), running, [running, joined]));
    await keepaliveTurn(h, []);
    const mark = logSinkMark();

    // Act
    await keepaliveTurn(h, []);

    // Assert: the anchor came after the fold, which the anchor takes out of the span.
    expect(refusedTurns(mark)).toEqual([]);
  });

  it("books no span entry for a fold the result reports after the reply that answered it", async () => {
    // Arrange: the transcript files the fold BEFORE the reply, but only the result states it.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const joined = await join(h, "turn-2");
    writeFoldTranscript(h, [foldLine(joined), replyLine("reply-1")]);
    await h.engine.onSdkMessage(consumed(assistantMessage("reply-1"), running, [running]));
    await h.engine.onSdkMessage(consumed(resultMessage("turn-1-result"), running, [running, joined]));
    await keepaliveTurn(h, []);
    const mark = logSinkMark();

    // Act
    await keepaliveTurn(h, []);

    // Assert
    expect(refusedTurns(mark)).toEqual([]);
  });

  it("keeps the fork point on the reply when the result reports a fold filed before it", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const joined = await join(h, "turn-2");
    writeFoldTranscript(h, [foldLine(joined), replyLine("reply-1")]);
    await h.engine.onSdkMessage(consumed(assistantMessage("reply-1"), running, [running]));
    await h.engine.onSdkMessage(consumed(resultMessage("turn-1-result"), running, [running, joined]));

    // Act
    const answer = await h.engine.getForkPoint(create(shimv1.GetForkPointRequestSchema, {}));

    // Assert
    if (answer.result.case !== "success") throw new Error(`expected a fork point, got ${answer.result.case ?? "nothing"}`);
    expect(answer.result.value.point?.extent).toMatchObject({ case: "throughRecord", value: { record: { value: "reply-1" } } });
  });

  it("keeps in the span a folded join that is the interrupted turn's last record", async () => {
    // Arrange: the fold is filed AFTER the last reply, with nothing answering it.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const joined = await join(h, "turn-2");
    writeFoldTranscript(h, [replyLine("reply-1"), foldLine(joined)]);
    await h.engine.onSdkMessage(consumed(assistantMessage("reply-1"), running, [running]));
    await h.engine.onSdkMessage(consumed(resultMessage("turn-1-result"), running, [running, joined]));
    await keepaliveTurn(h, []);
    const mark = logSinkMark();

    // Act
    await keepaliveTurn(h, []);

    // Assert
    expect(refusedTurns(mark)).toEqual([["turn-1", "real", [joined]]]);
  });

  it("writes the folded prompt's row naming the turn the vendor folded it into", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const joined = await join(h, "turn-2");

    // Act
    await h.engine.onSdkMessage(consumed(assistantMessage("after-the-tool"), running, [running, joined]));

    // Assert
    expect(promptRows(h)).toEqual([
      ["turn-1", undefined],
      ["turn-2", "turn-1"],
    ]);
  });

  it("charges the running turn's frames after a fold to the running turn", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const joined = await join(h, "turn-2");

    // Act
    await h.engine.onSdkMessage(consumed(assistantMessage("after-the-tool"), running, [running, joined]));

    // Assert
    expect(h.fold.contexts.at(-1)?.turnId?.value).toBe("turn-1");
  });

  it("opens no turn for a folded prompt: the slot is free once the running turn ends", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const joined = await join(h, "turn-2");
    await h.engine.onSdkMessage(consumed(assistantMessage("after-the-tool"), running, [running, joined]));

    // Act
    await h.engine.onSdkMessage(consumed(resultMessage("turn-1-result"), running, [running, joined]));

    // Assert
    expect((await startDuring(h, "turn-3")).result.case).toBe("success");
  });

  it("writes the unfolded prompt's row as its own turn right after the running turn's end", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    await join(h, "turn-2");

    // Act
    await h.engine.onSdkMessage(consumed(resultMessage("turn-1-result"), running, [running]));

    // Assert
    expect(promptRows(h)).toEqual([
      ["turn-1", undefined],
      ["turn-2", undefined],
    ]);
  });

  it("holds the send slot for the unfolded prompt's turn", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    await join(h, "turn-2");

    // Act
    await h.engine.onSdkMessage(consumed(resultMessage("turn-1-result"), running, [running]));

    // Assert
    const next = await startDuring(h, "turn-3");
    expect(next.result.case === "failure" ? next.result.value.kind.case : "accepted").toBe("turnAlreadyOpen");
  });

  it("charges the vendor's next turn to the unfolded prompt and closes it on its own result", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const joined = await join(h, "turn-2");
    await h.engine.onSdkMessage(consumed(resultMessage("turn-1-result"), running, [running]));
    await h.engine.onSdkMessage(consumed(assistantMessage("turn-2-reply"), joined, [joined]));
    const charged = h.fold.contexts.at(-1)?.turnId?.value;

    // Act
    await h.engine.onSdkMessage(consumed(resultMessage("turn-2-result"), joined, [joined]));

    // Assert
    expect([charged, (await startDuring(h, "turn-3")).result.case]).toEqual(["turn-2", "success"]);
  });

  // EVERY STOPPED TURN ENDS WITHIN A BOUND (container-sidebar-overhaul,
  // 2026-12-14: a vendor that never answered a stop left the turn in flight on
  // the daemon until its next boot).
  describe("a stopped turn the vendor never answers", () => {
    const INTERJECTION = create(conversationv1.AgentInterruptedByUserSchema, {
      command: { case: "interjection", value: create(conversationv1.AgentInterruptedByUserInterjectionSchema, {}) },
    });

    /** Fake the timers the bounded stop wait runs on, for this test alone. */
    const fakeTimers = (): void => {
      vi.useFakeTimers({ toFake: ["setTimeout", "clearTimeout"] });
      onTestFinished(() => {
        vi.useRealTimers();
      });
    };

    /** Kill turn-1, stating the user's interjection when `stated`. */
    const killTurn1 = (h: Harness, stated = true): Promise<shimv1.KillTurnResponse> =>
      h.engine.killTurn(
        create(shimv1.KillTurnRequestSchema, {
          turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
          ...(stated ? { commandedBy: INTERJECTION } : {}),
        }),
      );

    /** Every adoption row the engine wrote, in order. */
    const adoptions = (h: Harness): conversationv1.AgentPrompt[] =>
      h.persistence.buffered.flatMap((entry) =>
        entry.item.kind === "prompt" && entry.item.prompt.origin === conversationv1.PromptOrigin.VENDOR_STARTED
          ? [entry.item.prompt]
          : [],
      );

    /** A frame stamped as the vendor's answer to the send `uuid`. */
    const stampedWith = (message: SdkMessage, uuid: string): SdkMessage =>
      ({ ...message, user_message_uuid: uuid, user_message_uuids: [uuid] }) as SdkMessage;

    /** The terminals the shim wrote itself for a stop the vendor never answered. */
    const shimTerminals = (h: Harness): PersistEntry[] =>
      [...h.persistence.durable, ...h.persistence.buffered].filter((entry) =>
        entry.source.vendorUuid.startsWith("stop-unanswered-"),
      );

    /** A started session with turn-1 running, killed, and its timers faked. */
    async function killedTurn(h: Harness, stated = true): Promise<void> {
      await started(h);
      await realPrompt(h, "turn-1");
      fakeTimers();
      await killTurn1(h, stated);
    }

    it("writes nothing of its own until the bound runs out", async () => {
      // Arrange
      const h = harness();
      await killedTurn(h);

      // Act
      vi.advanceTimersByTime(199);

      // Assert
      expect(shimTerminals(h)).toEqual([]);
    });

    it("writes the stopped turn's interrupted terminal with the stop's command once the bound runs out", async () => {
      // Arrange
      const h = harness();
      await killedTurn(h);

      // Act
      vi.advanceTimersByTime(200);

      // Assert
      const [entry] = shimTerminals(h);
      const frame = entry?.item.kind === "frame" ? entry.item.frame : undefined;
      const outcome = frame?.result.case === "success" ? frame.result.value.outcome : undefined;
      const cause = outcome?.case === "interrupted" ? outcome.value.cause : undefined;
      expect({
        count: shimTerminals(h).length,
        turn: entry?.turn?.value,
        discriminator: entry?.source.discriminator,
        keepalive: entry?.keepalive,
        cause: cause?.case,
        command: cause?.case === "byUser" ? cause.value.command.case : undefined,
      }).toEqual({
        count: 1,
        turn: "turn-1",
        discriminator: "agent_frame.success.interrupted.by_user",
        keepalive: false,
        cause: "byUser",
        command: "interjection",
      });
    });

    it("concludes a stop issued with no stated command with an empty by_user cause", async () => {
      // Arrange
      const h = harness();
      await killedTurn(h, false);

      // Act
      vi.advanceTimersByTime(200);

      // Assert
      const entry = shimTerminals(h)[0];
      const frame = entry?.item.kind === "frame" ? entry.item.frame : undefined;
      const outcome = frame?.result.case === "success" ? frame.result.value.outcome : undefined;
      const cause = outcome?.case === "interrupted" ? outcome.value.cause : undefined;
      expect([cause?.case, cause?.case === "byUser" ? cause.value.command.case : "none"]).toEqual(["byUser", undefined]);
    });

    it("records the conclusion at ERROR with the turn, the bound, the measured wait and the reason", async () => {
      // Arrange
      const h = harness();
      await killedTurn(h);
      const mark = logSinkMark();

      // Act
      vi.advanceTimersByTime(200);

      // Assert
      const record = logRecordsSince(mark).find((entry) => entry.message.startsWith("concluded a stopped turn the vendor never answered"));
      expect(record).toMatchObject({
        level: "error",
        context: {
          turn_id: "turn-1",
          bound_ms: 200,
          measured_ms: 0,
          detail: "the vendor never answered the stop within the bound; the shim concluded the interrupted turn itself",
        },
      });
    });

    it("writes no terminal of its own when the vendor answers the stop within the bound", async () => {
      // Arrange
      const h = harness();
      await killedTurn(h);
      await h.engine.onSdkMessage(resultMessage("turn-1-stop-result"));

      // Act
      vi.advanceTimersByTime(1_000);

      // Assert
      expect(shimTerminals(h)).toEqual([]);
    });

    it("drops a late stop result for the turn it concluded, folding nothing and adopting nothing", async () => {
      // Arrange
      const h = harness();
      await killedTurn(h);
      vi.advanceTimersByTime(200);
      const folded = h.fold.contexts.length;

      // Act
      await h.engine.onSdkMessage(resultMessage("turn-1-late-stop-result"));

      // Assert
      expect({ folded: h.fold.contexts.length - folded, adopted: adoptions(h).length, terminals: shimTerminals(h).length }).toEqual({
        folded: 0,
        adopted: 0,
        terminals: 1,
      });
    });

    it("drops a late stop result stamped with the stopped turn's send", async () => {
      // Arrange
      const h = harness();
      await started(h);
      await realPrompt(h, "turn-1");
      const send = h.minted.at(-1) ?? "";
      fakeTimers();
      await killTurn1(h);
      vi.advanceTimersByTime(200);
      const folded = h.fold.contexts.length;

      // Act
      await h.engine.onSdkMessage(stampedWith(resultMessage("turn-1-late-stop-result"), send));

      // Assert
      expect(h.fold.contexts.length - folded).toBe(0);
    });

    it("records the dropped late stop result at INFO with the turn", async () => {
      // Arrange
      const h = harness();
      await killedTurn(h);
      vi.advanceTimersByTime(200);
      const mark = logSinkMark();

      // Act
      await h.engine.onSdkMessage(resultMessage("turn-1-late-stop-result"));

      // Assert
      expect(logRecordsSince(mark).find((entry) => entry.message.startsWith("dropped the vendor's late stop result"))).toMatchObject({
        level: "info",
        context: { turn_id: "turn-1" },
      });
    });

    it("takes a new StartTurn after a dropped late stop result", async () => {
      // Arrange
      const h = harness();
      await killedTurn(h);
      vi.advanceTimersByTime(200);
      await h.engine.onSdkMessage(resultMessage("turn-1-late-stop-result"));

      // Act
      const response = await startDuring(h, "turn-3");

      // Assert
      expect(response.result.case).toBe("success");
    });

    it("forgets the turns it concluded once a real turn opens, so a later unstamped result is folded", async () => {
      // Arrange
      const h = harness();
      await killedTurn(h);
      vi.advanceTimersByTime(200);
      await realPrompt(h, "turn-3");
      const folded = h.fold.contexts.length;
      const mark = logSinkMark();

      // Act
      await h.engine.onSdkMessage(resultMessage("unstamped-result"));

      // Assert
      expect({
        folded: h.fold.contexts.length - folded,
        dropped: logRecordsSince(mark).filter((entry) => entry.message.startsWith("dropped the vendor's late stop result")).length,
      }).toEqual({ folded: 1, dropped: 0 });
    });

    it("opens the prompt waiting to join the stopped turn as its own turn, after the stopped turn's terminal", async () => {
      // Arrange
      const h = harness();
      await started(h);
      await realPrompt(h, "turn-1");
      await join(h, "turn-2");
      fakeTimers();
      await killTurn1(h);

      // Act
      vi.advanceTimersByTime(200);

      // Assert
      expect(rowsAfterStart(h).slice(-2)).toEqual(["terminal:turn-1", "prompt:turn-2"]);
    });

    it("concludes a stopped turn whose query dies before the bound, ahead of the join waiting on it", async () => {
      // Arrange
      const h = harness();
      await started(h);
      await realPrompt(h, "turn-1");
      await join(h, "turn-2");
      await killTurn1(h);

      // Act
      h.queries[0]?.query.end();
      await new Promise((resolve) => setImmediate(resolve));

      // Assert
      expect({ rows: rowsAfterStart(h).slice(-3), stopTerminals: shimTerminals(h).length }).toEqual({
        rows: ["terminal:turn-1", "prompt:turn-2", "terminal:turn-2"],
        stopTerminals: 1,
      });
    });

    it("concludes a stopped turn the session is torn down under before the bound", async () => {
      // Arrange
      const h = harness();
      await started(h);
      await realPrompt(h, "turn-1");
      await killTurn1(h);

      // Act
      await h.engine.standDown("SIGTERM");

      // Assert
      expect(shimTerminals(h).map((entry) => entry.turn?.value)).toEqual(["turn-1"]);
    });
  });

  it("keeps the waiting prompt waiting while the killed turn's stop result is owed", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await join(h, "turn-2");

    // Act
    await h.engine.killTurn(
      create(shimv1.KillTurnRequestSchema, { turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }) }),
    );

    // Assert
    expect(promptRows(h)).toEqual([["turn-1", undefined]]);
  });

  it("opens the waiting prompt as its own turn after the killed turn's stop result is written", async () => {
    // Arrange: a stop leaves the slot before the vendor's stop result arrives
    // (merge-queue-stall-triage, 2026-11-16: the join ran and ended first).
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await join(h, "turn-2");
    await h.engine.killTurn(
      create(shimv1.KillTurnRequestSchema, { turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }) }),
    );

    // Act
    await h.engine.onSdkMessage(resultMessage("turn-1-stop-result"));

    // Assert
    expect({ stopCharged: h.fold.contexts.at(-1)?.turnId?.value, prompts: promptRows(h) }).toEqual({
      stopCharged: "turn-1",
      prompts: [
        ["turn-1", undefined],
        ["turn-2", undefined],
      ],
    });
  });

  it("ends the waiting prompt's turn too when the query dies, after the running turn's terminal", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await join(h, "turn-2");

    // Act
    h.queries[0]?.query.end();
    await new Promise((resolve) => setImmediate(resolve));

    // Assert
    expect(rowsAfterStart(h).slice(-3)).toEqual(["terminal:turn-1", "prompt:turn-2", "terminal:turn-2"]);
  });

  it("ends the waiting prompt's turn too when the session is torn down, after the running turn's terminal", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await join(h, "turn-2");

    // Act
    await h.engine.standDown("SIGTERM");

    // Assert
    expect(rowsAfterStart(h).slice(-3)).toEqual(["terminal:turn-1", "prompt:turn-2", "terminal:turn-2"]);
  });

  it("interrupts nothing to send a prompt to join the running turn", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");

    // Act
    await join(h, "turn-2");

    // Assert
    expect(h.queries[0]?.query.calls ?? []).not.toContain("interrupt");
  });

  it("writes every folded prompt's row naming the running turn, in the order the vendor took them", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const second = await join(h, "turn-2");
    const third = await join(h, "turn-3");

    // Act
    await h.engine.onSdkMessage(consumed(assistantMessage("after-the-tool"), running, [running, second, third]));

    // Assert
    expect(promptRows(h)).toEqual([
      ["turn-1", undefined],
      ["turn-2", "turn-1"],
      ["turn-3", "turn-1"],
    ]);
  });

  it("opens the first unfolded join as its own turn and folds the rest of the vendor's batch into it", async () => {
    // Arrange: the vendor runs both queued prompts as one batch, answering the last.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const second = await join(h, "turn-2");
    const third = await join(h, "turn-3");
    await h.engine.onSdkMessage(consumed(resultMessage("turn-1-result"), running, [running]));

    // Act
    await h.engine.onSdkMessage(consumed(assistantMessage("batch-reply"), third, [second, third]));

    // Assert
    expect(promptRows(h)).toEqual([
      ["turn-1", undefined],
      ["turn-2", undefined],
      ["turn-3", "turn-2"],
    ]);
  });

  it("charges the vendor's batch to the first unfolded join's turn", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const second = await join(h, "turn-2");
    const third = await join(h, "turn-3");
    await h.engine.onSdkMessage(consumed(resultMessage("turn-1-result"), running, [running]));

    // Act
    await h.engine.onSdkMessage(consumed(assistantMessage("batch-reply"), third, [second, third]));

    // Assert
    expect(h.fold.contexts.at(-1)?.turnId?.value).toBe("turn-2");
  });

  it("closes the first unfolded join's turn on the batch's result, freeing the slot", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const second = await join(h, "turn-2");
    const third = await join(h, "turn-3");
    await h.engine.onSdkMessage(consumed(resultMessage("turn-1-result"), running, [running]));
    await h.engine.onSdkMessage(consumed(assistantMessage("batch-reply"), third, [second, third]));

    // Act
    await h.engine.onSdkMessage(consumed(resultMessage("batch-result"), third, [second, third]));

    // Assert
    expect((await startDuring(h, "turn-4")).result.case).toBe("success");
  });

  it("runs a join the vendor left out of the batch as its own turn once the batch ends", async () => {
    // Arrange: the vendor runs turn-2 alone, so turn-3 is still queued behind it.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const second = await join(h, "turn-2");
    await join(h, "turn-3");
    await h.engine.onSdkMessage(consumed(resultMessage("turn-1-result"), running, [running]));
    await h.engine.onSdkMessage(consumed(assistantMessage("turn-2-reply"), second, [second]));

    // Act
    await h.engine.onSdkMessage(consumed(resultMessage("turn-2-result"), second, [second]));

    // Assert
    expect(promptRows(h)).toEqual([
      ["turn-1", undefined],
      ["turn-2", undefined],
      ["turn-3", undefined],
    ]);
  });

  it("ends the turn the vendor dropped when its join's turn answers, and runs the join as its own turn", async () => {
    // Arrange: the vendor drops turn-1's prompt (doom, 2026-11-11), so the first
    // reply it sends answers the prompt sent to join turn-1.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const second = await join(h, "turn-2");

    // Act
    await h.engine.onSdkMessage(consumed(assistantMessage("turn-2-reply"), second, [second]));

    // Assert
    expect({
      concluded: h.fold.absorbed.map((entry) => entry.turn),
      rows: rowsAfterStart(h).slice(-1),
      charged: h.fold.contexts.at(-1)?.turnId?.value,
    }).toEqual({ concluded: ["turn-1"], rows: ["prompt:turn-2"], charged: "turn-2" });
  });

  it("frees the slot when the join's turn ends after the vendor dropped the turn it joined", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const second = await join(h, "turn-2");
    await h.engine.onSdkMessage(consumed(assistantMessage("turn-2-reply"), second, [second]));

    // Act
    await h.engine.onSdkMessage(consumed(resultMessage("turn-2-result"), second, [second]));

    // Assert
    expect((await startDuring(h, "turn-3")).result.case).toBe("success");
  });

  it("ends every waiting prompt's turn when the query dies, in the order they were sent", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await join(h, "turn-2");
    await join(h, "turn-3");

    // Act
    h.queries[0]?.query.end();
    await new Promise((resolve) => setImmediate(resolve));

    // Assert
    expect(rowsAfterStart(h).slice(-5)).toEqual([
      "terminal:turn-1",
      "prompt:turn-2",
      "terminal:turn-2",
      "prompt:turn-3",
      "terminal:turn-3",
    ]);
  });
});

/**
 * A REPLY IS MATCHED TO THE SEND THAT CAUSED IT BY ID (owner ruling 2026-09-28).
 *
 * Every send carries a client uuid the vendor echoes on the reply, and the
 * shim attributes each vendor turn by that echo alone. The failure mode
 * excluded is the race the adoption left open: a vendor-started turn landing
 * the instant before a StartTurn's own answer was charged to the StartTurn.
 */
/**
 * A JOINING PROMPT AN ASK OVERTOOK IS TAKEN BACK (conversation.v1
 * SessionJoinWithdrawn). The ask puts the running turn's next tool boundary
 * behind the user's answer, so every prompt still waiting to join is asked out
 * of the vendor's queue, and the vendor's answer decides its one door.
 */
describe("a prompt waiting to join when an ask opens", () => {
  /** Run turn-1 and send turn-2 to join it; answers turn-1's and the join's client uuids. */
  async function joining(h: Harness): Promise<{ running: string; joined: string }> {
    await started(h);
    await realPrompt(h, "turn-1");
    const running = h.minted.at(-1) ?? "";
    const response = await sendJoin(h, "turn-2");
    if (response.result.case !== "success") throw new Error(`the join was refused: ${response.result.case}`);
    return { running, joined: h.minted.at(-1) ?? "" };
  }

  /** Open a permission ask on the main agent, which blocks the vendor. */
  function openAsk(h: Harness): void {
    const spec = h.queries[0]?.spec;
    if (spec === undefined) throw new Error("no query");
    void spec.canUseTool("Bash", {}, { signal: new AbortController().signal, toolUseID: "toolu_ask", requestId: "r" });
  }

  /** Every withdrawal stated, as [turn, into]. */
  const withdrawals = (spy: PushSpy): [string, string][] =>
    pushedOfArm(spy, "joinWithdrawn").map((update) =>
      update.update.case === "joinWithdrawn"
        ? [update.update.value.turn?.value ?? "", update.update.value.into?.value ?? ""]
        : ["", ""],
    );

  /** Every prompt row written, by turn, in order. */
  const promptTurns = (h: Harness): string[] =>
    [...h.persistence.durable, ...h.persistence.buffered].flatMap((entry) =>
      entry.item.kind === "prompt" ? [entry.item.prompt.id?.value ?? ""] : [],
    );

  it("asks the vendor to give back the waiting prompt by its send's uuid the moment the ask opens", async () => {
    // Arrange
    const h = harness();
    const { joined } = await joining(h);

    // Act
    openAsk(h);

    // Assert
    expect(h.queries[0]?.query.cancelledUuids).toEqual([joined]);
  });

  it("states the prompt the vendor gave back withdrawn, naming the turn it was to join", async () => {
    // Arrange
    const h = harness();
    await joining(h);
    const pushed = vi.spyOn(h.engine.pushes, "push");

    // Act
    openAsk(h);

    // Assert
    await untilPushed(h.engine.pushes, "expect(withdrawals(pushed)).toEqual([['turn-2', 'turn-1']]);", () =>
      holds(() => {
        expect(withdrawals(pushed)).toEqual([["turn-2", "turn-1"]]);
      }),
    );
  });

  it("runs no turn for the withdrawn prompt once the running turn ends", async () => {
    // Arrange
    const h = harness();
    const { running } = await joining(h);
    const pushed = vi.spyOn(h.engine.pushes, "push");
    openAsk(h);
    await untilPushed(h.engine.pushes, "expect(withdrawals(pushed)).toHaveLength(1);", () =>
      holds(() => {
        expect(withdrawals(pushed)).toHaveLength(1);
      }),
    );

    // Act
    await h.engine.onSdkMessage({ ...resultMessage("turn-1-result"), user_message_uuid: running } as SdkMessage);

    // Assert
    expect([promptTurns(h), (await startDuring(h, "turn-3")).result.case]).toEqual([["turn-1"], "success"]);
  });

  it("keeps a prompt the vendor had already taken and states nothing withdrawn", async () => {
    // Arrange
    const h = harness({
      onQueryCreated: (query) => {
        query.cancelAsyncMessageAnswer = false;
      },
    });
    const { running } = await joining(h);
    const pushed = vi.spyOn(h.engine.pushes, "push");
    const mark = logSinkMark();
    openAsk(h);
    await untilLogged(mark, (records) => records.some((record) => record.message.includes("had already taken in the prompt")));

    // Act
    await h.engine.onSdkMessage({ ...resultMessage("turn-1-result"), user_message_uuid: running } as SdkMessage);

    // Assert
    expect([withdrawals(pushed), promptTurns(h)]).toEqual([[], ["turn-1", "turn-2"]]);
  });

  it("records at error a vendor that does not answer the give-back, and keeps the prompt waiting", async () => {
    // Arrange
    const h = harness({
      onQueryCreated: (query) => {
        query.cancelAsyncMessageRejects = new Error("the control channel closed");
      },
    });
    await joining(h);
    const pushed = vi.spyOn(h.engine.pushes, "push");
    const mark = logSinkMark();

    // Act
    openAsk(h);

    // Assert
    await untilLogged(mark, (records) =>
      records.some((entry) => entry.message.includes("did not answer the request to give back")),
    );
    const record = logRecordsSince(mark).find((entry) => entry.message.includes("did not answer the request to give back"));
    expect([record?.level, record?.context.cause, record?.context.turn_id, withdrawals(pushed)]).toEqual([
      "error",
      "the control channel closed",
      "turn-2",
      [],
    ]);
  });

  it("asks the vendor for nothing when no prompt waits to join", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");

    // Act
    openAsk(h);

    // Assert
    expect(h.queries[0]?.query.cancelledUuids).toEqual([]);
  });

  it("refuses a prompt sent to join while an ask is open, pushing nothing", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const minted = h.minted.length;
    openAsk(h);

    // Act
    const response = await sendJoin(h, "turn-2");

    // Assert
    expect([response.result.case === "failure" ? response.result.value.kind.case : "accepted", h.minted.length]).toEqual([
      "askOpen",
      minted,
    ]);
  });
});

describe("replies matched to their send by id", () => {
  /** The turn id the fold was handed for each message, in order, from `mark`. */
  const turnsFrom = (h: Harness, mark: number): (string | undefined)[] =>
    h.fold.contexts.slice(mark).map((context) => context.turnId?.value);

  /** Every adoption row the engine wrote, in order. */
  const adoptions = (h: Harness): string[] =>
    h.persistence.buffered.flatMap((entry) =>
      entry.item.kind === "prompt" && entry.item.prompt.origin === conversationv1.PromptOrigin.VENDOR_STARTED
        ? [entry.item.prompt.id?.value ?? ""]
        : [],
    );

  /** A frame stamped as answering `uuid`. */
  const stampedWith = (message: SdkMessage, uuid: string): SdkMessage =>
    ({ ...message, user_message_uuid: uuid, user_message_uuids: [uuid] }) as SdkMessage;

  it("attributes each turn's output to its own turn when a StartTurn races a vendor-started turn", async () => {
    // Arrange: the StartTurn's send is in the vendor's queue, and the vendor
    // runs a turn of its own first.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const send = h.minted.at(-1) ?? "";
    const mark = h.fold.contexts.length;

    // Act
    await h.engine.onSdkMessage(assistantMessage("vendor-reply"));
    await h.engine.onSdkMessage(resultMessage("vendor-result"));
    await h.engine.onSdkMessage(stampedWith(assistantMessage("turn-1-reply"), send));
    await h.engine.onSdkMessage(stampedWith(resultMessage("turn-1-result"), send));

    // Assert
    const vendorTurn = adoptions(h)[0];
    expect(turnsFrom(h, mark)).toEqual([vendorTurn, vendorTurn, "turn-1", "turn-1"]);
  });

  it("keeps the StartTurn's turn open across the vendor-started turn's result", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await h.engine.onSdkMessage(assistantMessage("vendor-reply"));

    // Act
    await h.engine.onSdkMessage(resultMessage("vendor-result"));

    // Assert
    const second = await startDuring(h, "turn-2");
    expect(second.result.case === "failure" ? second.result.value.kind.case : "accepted").toBe("turnAlreadyOpen");
  });

  it("closes the StartTurn's turn on its own stamped result", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const send = h.minted.at(-1) ?? "";
    await h.engine.onSdkMessage(assistantMessage("vendor-reply"));
    await h.engine.onSdkMessage(resultMessage("vendor-result"));

    // Act
    await h.engine.onSdkMessage(stampedWith(resultMessage("turn-1-result"), send));

    // Assert
    expect((await startDuring(h, "turn-2")).result.case).toBe("success");
  });

  it("matches two quick sends each by its own echo", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const first = h.minted.at(-1) ?? "";
    const mark = h.fold.contexts.length;
    await h.engine.onSdkMessage(stampedWith(assistantMessage("turn-1-reply"), first));
    await h.engine.onSdkMessage(stampedWith(resultMessage("turn-1-result"), first));
    await realPrompt(h, "turn-2");
    const second = h.minted.at(-1) ?? "";

    // Act
    await h.engine.onSdkMessage(stampedWith(assistantMessage("turn-2-reply"), second));
    await h.engine.onSdkMessage(stampedWith(resultMessage("turn-2-result"), second));

    // Assert
    expect([first !== second, turnsFrom(h, mark)]).toEqual([true, ["turn-1", "turn-1", "turn-2", "turn-2"]]);
  });

  it("concludes a vendor-started turn that folds the StartTurn's send in, before the send's own rows", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const send = h.minted.at(-1) ?? "";
    await h.engine.onSdkMessage(assistantMessage("vendor-reply"));

    // Act
    await h.engine.onSdkMessage(stampedWith(assistantMessage("folded-reply"), send));

    // Assert
    expect([h.fold.absorbed.map((entry) => entry.turn), h.fold.contexts.at(-1)?.turnId?.value]).toEqual([
      [adoptions(h)[0]],
      "turn-1",
    ]);
  });

  it("frees the adopted turn a fold absorbed, so the next vendor-started turn is adopted afresh", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const send = h.minted.at(-1) ?? "";
    await h.engine.onSdkMessage(assistantMessage("vendor-reply"));
    await h.engine.onSdkMessage(stampedWith(assistantMessage("folded-reply"), send));
    await h.engine.onSdkMessage(stampedWith(resultMessage("turn-1-result"), send));

    // Act
    await h.engine.onSdkMessage(assistantMessage("next-vendor-reply"));

    // Assert
    expect(adoptions(h)).toHaveLength(2);
  });

  it("attributes a reply echoing an unknown uuid to no turn, never guessing the open one", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");

    // Act
    await h.engine.onSdkMessage(stampedWith(assistantMessage("stray-reply"), "00000000-0000-4000-8000-00000000dead"));

    // Assert
    expect([h.fold.contexts.at(-1)?.turnId, adoptions(h)]).toEqual([undefined, []]);
  });

  it("records a reply echoing an unknown uuid at ERROR", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const mark = logSinkMark();

    // Act
    await h.engine.onSdkMessage(stampedWith(assistantMessage("stray-reply"), "00000000-0000-4000-8000-00000000dead"));

    // Assert
    expect(logRecordsSince(mark).map((record) => [record.level, record.message])).toContainEqual([
      "error",
      "a vendor frame echoed a client uuid the shim never sent; it is attributed to no send",
    ]);
  });

  it("charges a killed turn's stamped stop result to the killed turn", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const send = h.minted.at(-1) ?? "";
    await h.engine.killTurn(
      create(shimv1.KillTurnRequestSchema, { turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }) }),
    );

    // Act
    await h.engine.onSdkMessage(stampedWith(resultMessage("stopped-result"), send));

    // Assert
    expect([h.fold.contexts.at(-1)?.turnId?.value, adoptions(h)]).toEqual(["turn-1", []]);
  });

  it("serves the adopted turn as the turn in flight while a StartTurn waits behind it in the vendor", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await h.engine.onSdkMessage(assistantMessage("vendor-reply"));

    // Act
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    const failure = response.result.case === "failure" ? response.result.value : undefined;
    const inFlight = failure?.cause.case === "live" ? failure.cause.value.turnInFlight?.value : undefined;
    expect(inFlight).toBe(adoptions(h)[0]);
  });
});

describe("the keep-alive turn", () => {
  it("submits a marker-prefixed prompt when the session is idle", async () => {
    const h = harness();
    await started(h);

    keepaliveNow(h);
    await new Promise((resolve) => setImmediate(resolve));

    const prompt = h.persistence.buffered.find((entry) => entry.item.kind === "prompt");
    expect(prompt?.keepalive).toBe(true);
  });

  it("does NOT beat while a turn is in flight", async () => {
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    h.persistence.buffered.length = 0;

    h.scheduler.fireTimeout();
    await new Promise((resolve) => setImmediate(resolve));

    expect(h.persistence.buffered.filter((entry) => entry.item.kind === "prompt")).toEqual([]);
  });

  it("REWINDS the vendor context before the next real prompt", async () => {
    const h = harness();
    await started(h);
    // A real turn that leaves an ASSISTANT record, then a keep-alive turn.
    await realTurn(h, "turn-0", [assistantMessage("real-assistant-uuid")]);
    await keepaliveTurn(h, []);

    await realPrompt(h, "turn-1");

    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("real-assistant-uuid");
  });
});

/**
 * THE ROLLBACK RUNS BETWEEN BEATS.
 *
 * The bug of 2026-09-17: a keep-alive degenerated into a ~64,000-token block,
 * and because keep-alives were rewound only on the next REAL prompt, an idle
 * night with no real prompt let block after block pile up until the context
 * blew the client-side length guard. The fix rewinds the outstanding keep-alive
 * before sending the next, so the transcript never holds more than one.
 */
/**
 * THE KEEP-ALIVE TURN SERVES NOTHING (the leak of 2026-09-23).
 *
 * WHAT THIS GUARDS: that every row and push a keep-alive turn gives rise to —
 * its reply, its thinking, its usage, its terminal, its turn end — stays off
 * every served plane, and that the tag comes from the send the vendor says a
 * message answers. The failure mode being excluded is the owner's live one: a
 * turn the vendor ran on its own closed the keep-alive, and the keep-alive's
 * "." then arrived untagged and was drawn as a green final answer.
 */
describe("the keep-alive turn serves nothing", () => {
  /** Beat the cadence once and let the send land. */
  async function beat(h: Harness): Promise<void> {
    keepaliveNow(h);
    await new Promise((resolve) => setImmediate(resolve));
  }

  /**
   * A fold that behaves like the real converter in the one respect under test:
   * every row it produces carries the context's tag, and an assistant message
   * also produces a usage fact.
   */
  function taggingFold(h: Harness): void {
    h.fold.entriesFor = (message) => {
      const keepalive = h.fold.contexts.at(-1)?.keepalive ?? false;
      const rows: PersistEntry[] = [
        { ...activityEntry(`unit-${message.uuid}`, { case: undefined }, `frame-${message.uuid}`), keepalive },
      ];
      if (message.type === "assistant") {
        rows.push({
          ...foldEntry(
            {
              kind: "session_update",
              update: create(conversationv1.SessionUpdateSchema, {
                update: { case: "rateLimitStatus", value: create(conversationv1.SessionRateLimitStatusSchema, {}) },
              }),
            },
            `usage-${message.uuid}`,
          ),
          keepalive,
        });
      }
      return rows;
    };
  }

  /** The persisted rows the fold produced for one vendor message. */
  const rowsFor = (h: Harness, uuid: string): PersistEntry[] =>
    h.persistence.buffered.filter((entry) => entry.source.vendorUuid.endsWith(uuid));

  /** A vendor message answering nobody: the vendor's own task-notification turn. */
  const vendorReply = (uuid: string): SdkMessage => assistantMessage(uuid);

  /** A thinking-progress frame of the running turn. */
  const thinking = (uuid: string): SdkMessage =>
    ({
      type: "system",
      subtype: "thinking_tokens",
      estimated_tokens: 10,
      estimated_tokens_delta: 10,
      uuid,
      session_id: "s",
    }) as never;

  it("sends the keep-alive with a client uuid of its own", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);

    // Act
    await beat(h);
    await new Promise((resolve) => setImmediate(resolve));

    // Assert
    expect(sends.at(-1)?.uuid).toBe(h.minted.at(-1));
  });

  it("sends a real prompt under a client uuid of its own (ruled 2026-09-28)", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);

    // Act
    await realPrompt(h, "turn-1");
    await new Promise((resolve) => setImmediate(resolve));

    // Assert
    expect(sends.at(-1)?.uuid).toBe(h.minted.at(-1));
  });

  it("sends a prompt's image to the vendor as an image block, in its place among the words", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    const imagePath = path.join(scratch(), "pasted.png");
    writeFileSync(imagePath, "PNG-BYTES");
    const said = create(conversationv1.UserSaidSchema, {
      content: create(conversationv1.UserContentSchema, {
        blocks: [
          ...(textSaid("look at").content?.blocks ?? []),
          create(conversationv1.UserContentBlockSchema, {
            block: {
              case: "image",
              value: create(conversationv1.ImageBlockSchema, {
                mediaType: "image/png",
                location: { case: "path", value: create(conversationv1.ImageBlockPathSchema, { path: imagePath }) },
              }),
            },
          }),
          ...(textSaid("and fix it").content?.blocks ?? []),
        ],
      }),
    });

    // Act
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-image" }),
        said,
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    await new Promise((resolve) => setImmediate(resolve));

    // Assert
    expect(sends.at(-1)?.message.content).toEqual([
      { type: "text", text: "look at" },
      { type: "image", source: { type: "base64", media_type: "image/png", data: Buffer.from("PNG-BYTES").toString("base64") } },
      { type: "text", text: `[the image above is the file ${imagePath}]` },
      { type: "text", text: "and fix it" },
    ]);
  });

  it("REFUSES a prompt whose image cannot be read, logging the path, and sends the vendor nothing", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    await new Promise((resolve) => setImmediate(resolve));
    const before = sends.length;
    const missing = path.join(scratch(), "gone.png");
    const said = create(conversationv1.UserSaidSchema, {
      content: create(conversationv1.UserContentSchema, {
        blocks: [
          create(conversationv1.UserContentBlockSchema, {
            block: {
              case: "image",
              value: create(conversationv1.ImageBlockSchema, {
                mediaType: "image/png",
                location: { case: "path", value: create(conversationv1.ImageBlockPathSchema, { path: missing }) },
              }),
            },
          }),
        ],
      }),
    });
    const mark = logSinkMark();

    // Act
    const response = await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-missing-image" }),
        said,
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    await new Promise((resolve) => setImmediate(resolve));

    // Assert
    const record = logRecordsSince(mark).find((r) => r.message === "the vendor refused the prompt");
    expect([
      response.result.case === "failure" ? response.result.value.kind.case : response.result.case,
      record?.level,
      String(record?.context.cause).includes(`the prompt's image ${missing} could not be read`),
      sends.length - before,
    ]).toEqual(["vendorRefused", "error", true, 0]);
  });

  it("keeps the keep-alive's reply off every page", async () => {
    // Arrange
    const h = harness();
    await started(h);
    taggingFold(h);
    await beat(h);

    // Act
    await h.engine.onSdkMessage(answering(h, assistantMessage("ka-reply")));

    // Assert
    expect(rowsFor(h, "ka-reply").map((row) => row.keepalive)).toEqual([true, true]);
  });

  it("keeps the keep-alive's terminal off every page", async () => {
    // Arrange
    const h = harness();
    await started(h);
    taggingFold(h);
    await beat(h);
    await h.engine.onSdkMessage(answering(h, assistantMessage("ka-reply")));

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));

    // Assert
    expect(rowsFor(h, "ka-result").map((row) => row.keepalive)).toEqual([true]);
  });

  it("keeps the keep-alive's thinking off every page", async () => {
    // Arrange
    const h = harness();
    await started(h);
    taggingFold(h);
    await beat(h);

    // Act
    await h.engine.onSdkMessage(answering(h, thinking("ka-thinking")));

    // Assert
    expect(rowsFor(h, "ka-thinking").map((row) => row.keepalive)).toEqual([true]);
  });

  it("pushes no usage fact the keep-alive's reply produced", async () => {
    // Arrange
    const h = harness();
    await started(h);
    taggingFold(h);
    await beat(h);

    // Act
    const arms = await pushedUpdates(
      h,
      (update) => (update.case === "rateLimitStatus" ? update.case : undefined),
      async () => {
        await h.engine.onSdkMessage(answering(h, assistantMessage("ka-reply")));
      },
    );

    // Assert
    expect(arms).toEqual([]);
  });

  it("pushes no model the keep-alive was answered on", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await beat(h);
    const reply = {
      ...assistantMessage("ka-reply"),
      message: { id: "msg_ka", role: "assistant", content: [], model: "some-fallback-model" },
    } as never;

    // Act
    const models = await pushedUpdates(
      h,
      // The session's own model is restated to a new subscriber; only the
      // keep-alive's would be news.
      (update) =>
        update.case === "modelChanged" && update.value.effectiveModel?.name === "some-fallback-model"
          ? update.value.effectiveModel.name
          : undefined,
      async () => {
        await h.engine.onSdkMessage(answering(h, reply));
      },
    );

    // Assert
    expect(models).toEqual([]);
  });

  it("pushes no fast-mode state the keep-alive's result restates", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await beat(h);
    const result = { ...resultMessage("ka-result"), fast_mode_state: "on" } as never;

    // Act
    const states = await pushedUpdates(
      h,
      (update) => (update.case === "fastMode" ? update.case : undefined),
      async () => {
        await h.engine.onSdkMessage(answering(h, result));
      },
    );

    // Assert
    expect(states).toEqual([]);
  });

  it("samples no context usage at the keep-alive's end", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const probes = (): number => h.queries[0]?.query.calls.filter((call) => call === "getContextUsage").length ?? 0;
    await beat(h);
    const before = probes();

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));

    // Assert
    expect(probes()).toBe(before);
  });

  it("re-probes no session facts at the keep-alive's end", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const probes = (): number => h.queries[0]?.query.calls.filter((call) => call === "mcpServerStatus").length ?? 0;
    await beat(h);
    const before = probes();

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));

    // Assert
    expect(probes()).toBe(before);
  });

  it("serves the rows of a turn the vendor ran while the keep-alive waited", async () => {
    // Arrange
    const h = harness();
    await started(h);
    taggingFold(h);
    await beat(h);

    // Act
    await h.engine.onSdkMessage(vendorReply("vendor-reply"));

    // Assert
    expect(rowsFor(h, "vendor-reply").map((row) => row.keepalive)).toEqual([false, false]);
  });

  it("names the adopted turn, never the keep-alive's, to the fold for a turn the vendor ran while the keep-alive waited", async () => {
    // Arrange: the keep-alive's turn id must reach no served row; the vendor's
    // own turn is adopted beside it (owner ruling 2026-09-27: every
    // vendor-started turn is a real turn with an id).
    const h = harness();
    await started(h);
    await beat(h);

    // Act
    await h.engine.onSdkMessage(vendorReply("vendor-reply"));

    // Assert
    expect(h.fold.contexts.at(-1)?.turnId?.value).toMatch(/^adopted-/);
  });

  it("keeps the keep-alive open across the result of a turn the vendor ran first", async () => {
    // Arrange: THE 2026-09-23 SEQUENCE.
    const h = harness();
    await started(h);
    await beat(h);
    await h.engine.onSdkMessage(vendorReply("vendor-reply"));

    // Act
    await h.engine.onSdkMessage(resultMessage("vendor-result"));

    // Assert: a real prompt still waits behind the keep-alive.
    expect(await settledSoon(startDuring(h, "turn-1"))).toBe(false);
  });

  it("keeps the keep-alive's answer off every page when it arrives after a vendor turn", async () => {
    // Arrange
    const h = harness();
    await started(h);
    taggingFold(h);
    await beat(h);
    await h.engine.onSdkMessage(vendorReply("vendor-reply"));
    await h.engine.onSdkMessage(resultMessage("vendor-result"));

    // Act
    await h.engine.onSdkMessage(answering(h, assistantMessage("ka-dot")));

    // Assert
    expect(rowsFor(h, "ka-dot").map((row) => row.keepalive)).toEqual([true, true]);
  });

  it("closes the keep-alive on its own result", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await beat(h);

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));

    // Assert: the next real prompt is accepted at once.
    expect((await startDuring(h, "turn-1")).result.case).toBe("success");
  });

  it("interrupts a keep-alive in flight when a real prompt arrives, and opens the prompt's turn on the keep-alive's result", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await beat(h);
    const starting = startDuring(h, "turn-1");
    await settledSoon(starting);
    const interrupted = h.queries.at(-1)?.query.calls.includes("interrupt");

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));
    const response = await starting;

    // Assert
    expect([interrupted, response.result.case]).toEqual([true, "success"]);
  });

  it("leaves a real turn right after a keep-alive tagged as served", async () => {
    // Arrange
    const h = harness();
    await started(h);
    taggingFold(h);
    await keepaliveTurn(h, []);
    await realPrompt(h, "turn-1");

    // Act
    await h.engine.onSdkMessage(answering(h, assistantMessage("real-reply")));

    // Assert
    expect([h.fold.contexts.at(-1)?.turnId?.value, ...rowsFor(h, "real-reply").map((row) => row.keepalive)]).toEqual([
      "turn-1",
      false,
      false,
    ]);
  });

  it("still samples context usage at a real turn's end after a keep-alive", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await keepaliveTurn(h, []);
    await realPrompt(h, "turn-1");
    const probes = (): number =>
      h.queries.reduce((sum, entry) => sum + entry.query.calls.filter((call) => call === "getContextUsage").length, 0);
    const before = probes();

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("real-result")));

    // Assert
    expect(probes()).toBeGreaterThan(before);
  });

  it("names no keep-alive as the turn in flight to a new watch", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await beat(h);
    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
    await iterator.next();

    // Act
    const second = await nextPush(iterator);
    await iterator.return?.();

    // Assert
    expect(second.frame.case === "sessionStarted" ? second.frame.value.turnInFlight : "not-started").toBeUndefined();
  });

  it("does not refuse KillSession over a keep-alive", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await beat(h);

    // Act
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    expect(response.result.case).not.toBe("failure");
  });

  it("does not refuse Hibernate over a keep-alive", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await beat(h);

    // Act
    const response = await h.engine.hibernate(create(shimv1.HibernateRequestSchema, {}));

    // Assert
    expect(response.result.case).not.toBe("failure");
  });

  it("re-delivers a keep-alive under the SAME client uuid when its rewind is refused", async () => {
    // Arrange: an anchor, one keep-alive of debt, and the next beat's rewind.
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await keepaliveTurn(h, []);
    await beat(h);
    await new Promise((resolve) => setImmediate(resolve));

    // Act
    await h.engine.onSdkMessage(
      errorResultMessage({ errors: ["No message found with message.uuid of: assistant-uuid"] }),
    );
    for (let attempt = 0; attempt < 50 && sends.filter((send) => send.uuid === h.minted.at(-1)).length < 2; attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }

    // Assert
    expect(sends.filter((send) => send.uuid === h.minted.at(-1)).length).toBe(2);
  });

  it("closes the keep-alive's scope, loudly, when it cannot be submitted", async () => {
    // Arrange: both the rewind and its plain-resume recovery fail to open.
    const h = harness({ createQueryFailsFrom: 1 });
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await keepaliveTurn(h, []);
    const before = logSinkMark();

    // Act
    await beat(h);
    for (let attempt = 0; attempt < 50; attempt++) await new Promise((resolve) => setImmediate(resolve));

    // Assert
    expect(logLevelFor(before, "a keep-alive's turn scope closed WITHOUT its answer")).toBe("info");
  });

  it("closes the keep-alive's scope when the vendor query dies under it", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await beat(h);
    const before = logSinkMark();

    // Act
    h.queries[0]?.query.end();
    for (let attempt = 0; attempt < 50; attempt++) await new Promise((resolve) => setImmediate(resolve));

    // Assert
    expect(logContextFor(before, "a keep-alive's turn scope closed WITHOUT its answer")?.reason).toMatch(
      /^the vendor query died/,
    );
  });
});

/**
 * A REAL PROMPT THAT ARRIVES DURING A KEEP-ALIVE (2026-09-23).
 *
 * WHAT THIS GUARDS: the keep-alive is invisible outside the shim, so a
 * StartTurn that lands while one runs — before its send, mid-stream, or as
 * its result arrives — is never refused: it waits inside the shim and opens its
 * turn once the keep-alive leaves the slot, delivering its prompt exactly once
 * and after the keep-alive's send.
 */
describe("a real prompt that arrives during a keep-alive", () => {
  it("before the keep-alive is sent: the start is accepted once the keep-alive answers", async () => {
    // Arrange: the beat has claimed the slot but not yet pushed its send.
    const h = harness({ drainSends: [] });
    await started(h);
    keepaliveNow(h);
    const starting = startDuring(h, "turn-1");
    await drainTurns();

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));

    // Assert
    expect((await starting).result.case).toBe("success");
  });

  it("before the keep-alive is sent: the keep-alive goes first and the prompt exactly once after", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    keepaliveNow(h);
    const starting = startDuring(h, "turn-1");
    await drainTurns();

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));
    await starting;
    await drainTurns();

    // Assert
    expect(sendKinds(sends)).toEqual(["keepalive", "real"]);
  });

  it("mid-stream: the start waits while the keep-alive is still answering", async () => {
    // Arrange
    const h = harness();
    await started(h);
    keepaliveNow(h);
    await drainTurns();
    await h.engine.onSdkMessage(answering(h, assistantMessage("ka-reply")));

    // Act
    const starting = startDuring(h, "turn-1");

    // Assert
    expect(await settledSoon(starting)).toBe(false);
  });

  it("mid-stream: the keep-alive's result releases the start, which is accepted", async () => {
    // Arrange
    const h = harness();
    await started(h);
    keepaliveNow(h);
    await drainTurns();
    await h.engine.onSdkMessage(answering(h, assistantMessage("ka-reply")));
    const starting = startDuring(h, "turn-1");

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));

    // Assert
    expect((await starting).result.case).toBe("success");
  });

  it("mid-stream: the prompt is sent exactly once, after the keep-alive", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    keepaliveNow(h);
    await drainTurns();
    await h.engine.onSdkMessage(answering(h, assistantMessage("ka-reply")));
    const starting = startDuring(h, "turn-1");

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));
    await starting;
    await drainTurns();

    // Assert
    expect(sendKinds(sends)).toEqual(["keepalive", "real"]);
  });

  it("at the keep-alive's result: a start arriving with it is accepted", async () => {
    // Arrange
    const h = harness();
    await started(h);
    keepaliveNow(h);
    await drainTurns();

    // Act: the result and the start race.
    const closing = h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));
    const starting = startDuring(h, "turn-1");
    await closing;

    // Assert
    expect((await starting).result.case).toBe("success");
  });

  it("at the keep-alive's result: the prompt is sent exactly once, after the keep-alive", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    keepaliveNow(h);
    await drainTurns();

    // Act
    const closing = h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));
    const starting = startDuring(h, "turn-1");
    await Promise.all([closing, starting]);
    await drainTurns();

    // Assert
    expect(sendKinds(sends)).toEqual(["keepalive", "real"]);
  });

  it("at the keep-alive's result: the prompt still rides the rewind to the last real record", async () => {
    // Arrange: a real turn leaves the anchor; the keep-alive after it is the debt.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-assistant-uuid")]);
    keepaliveNow(h);
    await drainTurns();

    // Act
    const closing = h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));
    const starting = startDuring(h, "turn-1");
    await Promise.all([closing, starting]);

    // Assert
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("real-assistant-uuid");
  });

  it("mid-stream: the prompt rides the rewind to the last real record", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-assistant-uuid")]);
    keepaliveNow(h);
    await drainTurns();
    const starting = startDuring(h, "turn-1");

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));
    await starting;

    // Assert
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("real-assistant-uuid");
  });

  it("names the real turn, never the keep-alive's, as the turn in flight once it opens", async () => {
    // Arrange
    const h = harness();
    await started(h);
    keepaliveNow(h);
    await drainTurns();
    const starting = startDuring(h, "turn-1");
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));
    await starting;
    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
    await iterator.next();

    // Act
    const second = await nextPush(iterator);
    await iterator.return?.();

    // Assert
    expect(second.frame.case === "sessionStarted" ? second.frame.value.turnInFlight?.value : "not-started").toBe(
      "turn-1",
    );
  });

  it("does not beat while a StartTurn is still being processed", async () => {
    // Arrange: the start is held inside its durable prompt write.
    const h = harness();
    await started(h);
    h.persistence.writeDurable = () => new Promise<void>(() => {});
    void startDuring(h, "turn-1");

    // Act
    h.scheduler.fireTimeout();
    await drainTurns();

    // Assert
    expect(h.minted).toEqual([]);
  });

  it("answers query_dead to a start waiting when the query dies under the keep-alive", async () => {
    // Arrange
    const h = harness();
    await started(h);
    keepaliveNow(h);
    await drainTurns();
    const starting = startDuring(h, "turn-1");

    // Act
    h.queries[0]?.query.end();

    // Assert
    const response = await starting;
    expect(response.result.case === "failure" ? response.result.value.kind.case : "accepted").toBe("queryDead");
  });

  it("delivers nothing for a start the caller abandons while it waits", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    keepaliveNow(h);
    await drainTurns();
    const caller = new AbortController();
    const starting = startDuring(h, "turn-1", caller.signal);

    // Act
    caller.abort();
    await starting;
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));
    await drainTurns();

    // Assert
    expect(sendKinds(sends)).toEqual(["keepalive"]);
  });

  it("re-delivers a refused-rewind keep-alive once and the waiting prompt once", async () => {
    // Arrange: an anchor, one keep-alive of debt, and the next beat's rewind,
    // with a real prompt already waiting behind that beat.
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await keepaliveTurn(h, []);
    keepaliveNow(h);
    await drainTurns();
    const starting = startDuring(h, "turn-1");

    // Act: the vendor refuses the anchor, then answers the re-delivered keep-alive.
    await h.engine.onSdkMessage(
      errorResultMessage({ errors: ["No message found with message.uuid of: assistant-uuid"] }),
    );
    await drainTurns();
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));
    await starting;
    await drainTurns();

    // Assert: the first keep-alive, the refused beat and its re-delivery, then the prompt.
    expect(sendKinds(sends.slice(1))).toEqual(["keepalive", "keepalive", "keepalive", "real"]);
  });

  it("ends the keep-alive's rewind watch when the keep-alive leaves the slot", async () => {
    // Arrange: the beat rewound, and the keep-alive then ends on an error that
    // is not about the anchor.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await keepaliveTurn(h, []);
    keepaliveNow(h);
    await drainTurns();
    const before = logSinkMark();

    // Act
    await h.engine.onSdkMessage(answering(h, errorResultMessage({ errors: ["overloaded"] })));

    // Assert
    expect(logLevelFor(before, "the keep-alive left the turn slot; its rewind watch ends with it")).toBe("debug");
  });

  it("serves a resumed session's prompt that arrived during a keep-alive", async () => {
    // Arrange: a warm resume, then a keep-alive with a prompt waiting behind it.
    // A 1-HOUR cache: a 5-minute one gets no keep-alive at all.
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [cacheLine(1_000_000, CACHE_TTL_1H_MS)]);
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;
    keepaliveNow(h);
    await drainTurns();
    const starting = startDuring(h, "turn-1");

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));

    // Assert
    expect((await starting).result.case).toBe("success");
  });
});

describe("the keep-alive rewind between beats", () => {
  it("rewinds the prior keep-alive before the next, to the last REAL record", async () => {
    // Arrange. A real turn leaves the anchor, then one keep-alive rides it.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);
    const afterFirst = h.queries.length;

    // Act. The SECOND beat is the first that owes a rollback.
    await keepaliveTurn(h, []);

    // Assert. Exactly one new query, resuming at the real record — the first
    // keep-alive is rewound out, so at most one is ever in the transcript.
    expect(h.queries.length).toBe(afterFirst + 1);
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("real-uuid");
  });

  it("does NOT rewind on the first keep-alive after a real turn", async () => {
    // The first beat owes nothing: no keep-alive has run since the anchor.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    const before = h.queries.length;

    await keepaliveTurn(h, []);

    expect(h.queries.length).toBe(before);
  });

  it("rewinds even a degenerate huge keep-alive response before the next cycle", async () => {
    // Arrange. The keep-alive leaves its OWN assistant record, as the runaway
    // 64k-token block did; the anchor must not move onto it.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, [assistantMessage("keepalive-degenerate-uuid")]);

    // Act.
    await keepaliveTurn(h, []);

    // Assert. The next beat rewinds to the real record, discarding the huge one.
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("real-uuid");
  });

  it("still rewinds the one outstanding keep-alive when a real prompt finally arrives", async () => {
    // Many idle cycles, then a real prompt: the existing real-prompt rewind
    // still removes the single keep-alive that is outstanding.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);
    await keepaliveTurn(h, []);
    await keepaliveTurn(h, []);

    await realPrompt(h, "turn-1");

    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("real-uuid");
  });

  it("numbers successive keep-alive prompts so no two beats are identical", async () => {
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);

    await keepaliveTurn(h, []);
    await keepaliveTurn(h, []);

    const texts: string[] = [];
    for (const entry of h.persistence.buffered) {
      if (entry.item.kind !== "prompt" || !entry.keepalive) continue;
      const said = entry.item.prompt.said;
      if (said === undefined) continue;
      const content = saidContent(said);
      if (typeof content !== "string") throw new Error("a keep-alive prompt is words alone");
      texts.push(content);
    }
    expect(texts.length).toBeGreaterThanOrEqual(2);
    expect(new Set(texts).size).toBe(texts.length);
  });
});

/**
 * A REWIND NEVER MEETS LIVE DETACHED WORK (owner ruling, 2026-10-14).
 *
 * A rewind replaces the vendor's query, and every background shell or agent
 * the old process ran dies with it. So the cadence sends no keep-alive while
 * any detached work is live, and a rewind that meets live work anyway is a
 * violated invariant, logged at ERROR before it proceeds.
 */
describe("the keep-alive spares live detached work", () => {
  /** The ERROR a rewind meeting live detached work is recorded under. */
  const VIOLATED =
    "INVARIANT VIOLATED: a keep-alive rewind is about to replace the vendor query while detached work is live; the replaced process ends that work";

  /** A real turn that leaves a background shell running past its result. */
  async function turnLeavingShell(h: Harness, turnId: string): Promise<void> {
    await realPrompt(h, turnId);
    await vendorRunsLive(h, "toolu_watch", "local_bash");
    await h.engine.onSdkMessage(answering(h, assistantMessage(`${turnId}-reply`)));
    await h.engine.onSdkMessage(answering(h, resultMessage(`${turnId}-result-uuid`)));
  }

  it("schedules no keep-alive when a turn ends with its background shell still live", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    await turnLeavingShell(h, "turn-0");

    // Assert
    expect(h.scheduler.pendingTimeout()).toBeUndefined();
  });

  it("replaces no query across what used to be a rewind while the shell is live", async () => {
    // Arrange: a keep-alive has run since the anchor, so the next beat would owe a rewind.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);
    await turnLeavingShell(h, "turn-1");
    const opened = h.queries.length;

    // Act: the interval passes, with nothing scheduled to fire.
    keepaliveNow(h);
    await drainTurns();

    // Assert
    expect([h.queries.length, h.scheduler.pendingTimeout()]).toEqual([opened, undefined]);
  });

  it("logs an ERROR naming the live work when a rewind is about to run over it", async () => {
    // Arrange: work the vendor reports live outside any real turn, the state
    // the design makes impossible, with a keep-alive owed a rewind.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);
    await vendorRunsLive(h, "toolu_stray", "local_bash");
    const mark = logSinkMark();

    // Act
    await realPrompt(h, "turn-1");

    // Assert
    const record = logRecordsSince(mark).find((entry) => entry.message === VIOLATED);
    expect([
      record?.level,
      record?.context.resume_session_at,
      (record?.context.detached_work as { tool_use_id: string }[] | undefined)?.map((item) => item.tool_use_id),
    ]).toEqual(["error", "real-uuid", ["toolu_stray"]]);
  });

  it("still performs the rewind after logging the violated invariant", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);
    await vendorRunsLive(h, "toolu_stray", "local_bash");
    const opened = h.queries.length;

    // Act
    await realPrompt(h, "turn-1");

    // Assert
    expect([h.queries.length, h.queries.at(-1)?.spec.resumeSessionAt]).toEqual([opened + 1, "real-uuid"]);
  });

  it("logs no violation for a rewind with nothing live", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);
    const mark = logSinkMark();

    // Act
    await realPrompt(h, "turn-1");

    // Assert
    expect([
      logRecordsSince(mark).filter((entry) => entry.message === VIOLATED),
      h.queries.at(-1)?.spec.resumeSessionAt,
    ]).toEqual([[], "real-uuid"]);
  });
});

/**
 * THE REWIND'S SPAN INVARIANT, end to end through the engine.
 *
 * Before any rewind discards anything, every turn between the anchor and now
 * must be keep-alive material: the keep-alive's own turn, or a vendor turn its
 * own rewind set off. A rewind that would discard anything else is refused at
 * ERROR, and the content is kept.
 */
describe("the keep-alive rewind's span invariant", () => {
  /** The REFUSED record, when one was written since `mark`. */
  const refusal = (mark: number) =>
    logRecordsSince(mark).find((entry) => entry.message.startsWith("the keep-alive rewind is REFUSED"));

  /** Every REWINDING record since `mark`, as the span kinds it discarded. */
  const rewoundSpans = (mark: number): string[][] =>
    logRecordsSince(mark)
      .filter((entry) => entry.message.startsWith("REWINDING the vendor context"))
      .map((entry) => (entry.context.discarded_span as { kind: string }[]).map((turn) => turn.kind));

  /** Every VENDOR_STARTED prompt row written. */
  const adoptions = (h: Harness): number =>
    h.persistence.buffered.filter(
      (entry) => entry.item.kind === "prompt" && entry.item.prompt.origin === conversationv1.PromptOrigin.VENDOR_STARTED,
    ).length;

  /** A background task's notification, with the vendor's status. */
  const notification = (uuid: string, status: "completed" | "stopped"): SdkMessage =>
    ({ type: "system", subtype: "task_notification", task_id: "bujbjom65", status, uuid, session_id: "s" }) as never;

  /** Beat the keep-alive, let the vendor run a turn of its own first, then answer the keep-alive. */
  async function keepaliveBesideVendorTurn(h: Harness, status: "completed" | "stopped", tag: string): Promise<void> {
    keepaliveNow(h);
    await drainTurns();
    await h.engine.onSdkMessage(notification(`notif-${tag}`, status));
    await h.engine.onSdkMessage(assistantMessage(`vendor-reply-${tag}`));
    await h.engine.onSdkMessage(resultMessage(`vendor-result-${tag}`));
    await h.engine.onSdkMessage(answering(h, resultMessage(`keepalive-result-${tag}`)));
  }

  it("carries a keep-alive that beat before the first real prompt, with no rewind", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const opened = h.queries.length;
    await keepaliveTurn(h, []);

    // Act
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);

    // Assert
    expect(h.queries.length).toBe(opened);
  });

  it("owes the next keep-alive no rewind for a keep-alive the first prompt carried", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const opened = h.queries.length;
    await keepaliveTurn(h, []);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);

    // Act
    await keepaliveTurn(h, []);

    // Assert
    expect(h.queries.length).toBe(opened);
  });

  it("discards only keep-alive turns across several beats and the real prompt after them", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    const mark = logSinkMark();

    // Act
    await keepaliveTurn(h, [assistantMessage("ka-1")]);
    await keepaliveTurn(h, [assistantMessage("ka-2")]);
    await keepaliveTurn(h, [assistantMessage("ka-3")]);
    await realPrompt(h, "turn-1");

    // Assert: three rewinds (two beats and the prompt), each of one keep-alive.
    expect(rewoundSpans(mark)).toEqual([["keepalive"], ["keepalive"], ["keepalive"]]);
  });

  it("names the keep-alive's send and answer in the span a rewind discards", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, [assistantMessage("ka-answer")]);
    const keepaliveSend = h.minted.at(-1);
    const mark = logSinkMark();

    // Act
    await realPrompt(h, "turn-1");

    // Assert
    const record = logRecordsSince(mark).find((entry) => entry.message.startsWith("REWINDING the vendor context"));
    expect((record?.context.discarded_span as { uuids: string[] }[])[0]?.uuids).toEqual([keepaliveSend, "ka-answer"]);
  });

  it("rewinds a real prompt that arrived mid-keep-alive past that keep-alive alone", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    keepaliveNow(h);
    await drainTurns();
    await h.engine.onSdkMessage(answering(h, assistantMessage("ka-reply")));
    const starting = startDuring(h, "turn-1");
    const mark = logSinkMark();

    // Act
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));
    await starting;

    // Assert
    expect([rewoundSpans(mark), h.queries.at(-1)?.spec.resumeSessionAt]).toEqual([[["keepalive"]], "real-uuid"]);
  });

  it("serves a turn answering a task that COMPLETED during a keep-alive", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);

    // Act
    await keepaliveBesideVendorTurn(h, "completed", "1");

    // Assert
    expect(adoptions(h)).toBe(1);
  });

  it("anchors the next rewind on a completed task's served turn, keeping it", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveBesideVendorTurn(h, "completed", "1");

    // Act
    await realPrompt(h, "turn-1");

    // Assert
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("vendor-reply-1");
  });

  it("discards only the keep-alive past a completed task's served turn", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveBesideVendorTurn(h, "completed", "1");
    const mark = logSinkMark();

    // Act
    await realPrompt(h, "turn-1");

    // Assert
    expect(rewoundSpans(mark)).toEqual([["keepalive"]]);
  });

  it("records no refusal for a completed task's served turn", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveBesideVendorTurn(h, "completed", "1");
    const mark = logSinkMark();

    // Act
    await realPrompt(h, "turn-1");

    // Assert
    expect(refusal(mark)).toBeUndefined();
  });

  it("delivers the real prompt the refused rewind preceded", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveBesideVendorTurn(h, "completed", "1");

    // Act
    await realPrompt(h, "turn-1");
    await drainTurns();

    // Assert
    expect(sendKinds(sends).at(-1)).toBe("real");
  });

  it("never adopts the turn answering a task the keep-alive's rewind STOPPED", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);

    // Act: the second beat rewinds, which stops the old query's task.
    await keepaliveBesideVendorTurn(h, "stopped", "1");

    // Assert
    expect(adoptions(h)).toBe(0);
  });

  it("never adopts the REPLY-LESS turn answering a replayed stop (the real CLI's shape)", async () => {
    // Arrange: ship-gns 2026-10-02 -- the stop, then a lone result.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);
    keepaliveNow(h);
    await drainTurns();
    await h.engine.onSdkMessage(notification("notif-1", "stopped"));

    // Act
    await h.engine.onSdkMessage(resultMessage("stop-result"));

    // Assert
    expect(adoptions(h)).toBe(0);
  });

  it("discards the stop's answer with the keep-alive at the next rewind", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);
    await keepaliveBesideVendorTurn(h, "stopped", "1");
    const mark = logSinkMark();

    // Act
    await realPrompt(h, "turn-1");

    // Assert
    expect([rewoundSpans(mark), h.queries.at(-1)?.spec.resumeSessionAt]).toEqual([
      [["keepalive", "keepalive_consequence"]],
      "real-uuid",
    ]);
  });

  it("never adopts the turn answering a stop a REAL prompt's rewind caused", async () => {
    // Arrange: the prompt's rewind replaced the query; the vendor reports the
    // old query's task stopped ahead of the prompt's own turn.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);
    await realPrompt(h, "turn-1");

    // Act
    await h.engine.onSdkMessage(notification("notif-1", "stopped"));
    await h.engine.onSdkMessage(assistantMessage("stop-reply"));
    await h.engine.onSdkMessage(resultMessage("stop-result"));

    // Assert
    expect(adoptions(h)).toBe(0);
  });

  /** A main-thread user record: a tool result, or the vendor's interrupt marker. */
  const userRecord = (uuid: string): SdkMessage =>
    ({ type: "user", uuid, session_id: "s", parent_tool_use_id: null, message: { role: "user", content: [] } }) as never;

  it("anchors the next rewind on an interrupted turn's own last record, keeping it", async () => {
    // Arrange: the turn's tool result (or the vendor's interrupt marker) lands
    // after its last answer, as an interrupt mid-tool leaves it.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid"), userRecord("tool-result-uuid")]);
    await keepaliveTurn(h, []);

    // Act
    await keepaliveTurn(h, []);

    // Assert
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("tool-result-uuid");
  });

  it("records no refusal for an interrupted turn's own last record", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid"), userRecord("tool-result-uuid")]);
    await keepaliveTurn(h, []);
    const mark = logSinkMark();

    // Act
    await keepaliveTurn(h, []);

    // Assert
    expect(refusal(mark)).toBeUndefined();
  });

  it("REFUSES a rewind past a real prompt the vendor never answered, keeping it", async () => {
    // Arrange: turn-1 ended with NO record at all -- not even the interrupt
    // marker an interrupted turn streams -- so its prompt record lies past
    // turn-0's anchor with nothing of the turn to anchor on.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await realTurn(h, "turn-1", []);
    await keepaliveTurn(h, []);
    const opened = h.queries.length;

    // Act
    await keepaliveTurn(h, []);

    // Assert
    expect(h.queries.length).toBe(opened);
  });

  it("names the unanswered real prompt's turn and record in that refusal", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await realPrompt(h, "turn-1");
    const promptRecord = h.minted.at(-1);
    await h.engine.onSdkMessage(answering(h, resultMessage("turn-1-result")));
    await keepaliveTurn(h, []);
    const mark = logSinkMark();

    // Act
    await keepaliveTurn(h, []);

    // Assert
    const offending = refusal(mark)?.context.offending as { turn_id: string; kind: string; uuids: string[] }[];
    expect(offending.map((turn) => [turn.turn_id, turn.kind, turn.uuids])).toEqual([
      ["turn-1", "real", [promptRecord]],
    ]);
  });

  it("refuses ONCE: the beat after a refusal rewinds nothing and refuses nothing", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await realTurn(h, "turn-1", []);
    await keepaliveTurn(h, []);
    await keepaliveTurn(h, []);
    const mark = logSinkMark();

    // Act
    await keepaliveTurn(h, []);

    // Assert
    expect(refusal(mark)).toBeUndefined();
  });

  it("anchors afresh on the next real reply after a refusal", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await realTurn(h, "turn-1", []);
    await keepaliveTurn(h, []);
    await keepaliveTurn(h, []);
    await realTurn(h, "turn-2", [assistantMessage("real-uuid-2")]);
    await keepaliveTurn(h, []);

    // Act
    await keepaliveTurn(h, []);

    // Assert
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("real-uuid-2");
  });

  it("never loops on a stop every rewind replays: each rewind resumes at the same real anchor", async () => {
    // THE SHIP-GNS LOOP (2026-10-02): every keep-alive's rewind stopped a task,
    // and the vendor answered the stop in a turn of its own.
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);
    const opened = h.queries.length;

    // Act
    for (const beat of ["1", "2", "3"]) await keepaliveBesideVendorTurn(h, "stopped", beat);

    // Assert: one rewind per beat, every one to the real anchor.
    expect(h.queries.slice(opened).map((query) => query.spec.resumeSessionAt)).toEqual([
      "real-uuid",
      "real-uuid",
      "real-uuid",
    ]);
  });

  it("never adopts a turn across a stop every rewind replays", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);

    // Act
    for (const beat of ["1", "2", "3"]) await keepaliveBesideVendorTurn(h, "stopped", beat);

    // Assert
    expect(adoptions(h)).toBe(0);
  });

  it("never refuses a rewind across a stop every rewind replays", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);
    const mark = logSinkMark();

    // Act
    for (const beat of ["1", "2", "3"]) await keepaliveBesideVendorTurn(h, "stopped", beat);

    // Assert
    expect(refusal(mark)).toBeUndefined();
  });
});

/**
 * THE MANUAL RESET (SIGUSR2 backdoor; ruled 2026-09-17).
 *
 * `resetKeepalives` is the same collapse the per-cycle rewind performs, run on
 * demand rather than before a beat or a real prompt. It shares the exact
 * rollback: a replacement query bound with `resumeSessionAt` at the last real
 * record, never a hand-edit of the vendor's transcript file.
 */
describe("resetKeepalives (the manual keep-alive reset)", () => {
  it("collapses an outstanding keep-alive turn back to the last real record", async () => {
    // Arrange. The one keep-alive beat after a real turn owes nothing YET (see
    // "does NOT rewind on the first keep-alive after a real turn" above) but
    // leaves the debt outstanding once it ends — exactly the state the manual
    // reset exists to collapse on demand, instead of waiting for the next beat
    // or real prompt to do it.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(h, []);
    const beforeReset = h.queries.length;

    // Act.
    await h.engine.resetKeepalives();

    // Assert. A new query was opened, resuming at the last real record.
    expect(h.queries.length).toBe(beforeReset + 1);
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("real-uuid");
  });

  it("is a safe no-op when no keep-alive turns are outstanding", async () => {
    // Arrange. A real turn with no keep-alive since it: nothing is owed.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    const before = h.queries.length;

    // Act.
    await h.engine.resetKeepalives();

    // Assert. No query was replaced.
    expect(h.queries.length).toBe(before);
  });

  it("is a safe no-op when no session has been bound yet", async () => {
    // Arrange: a fresh engine, never started.
    const h = harness();

    // Act, Assert.
    await expect(h.engine.resetKeepalives()).resolves.toBeUndefined();
    expect(h.queries.length).toBe(0);
  });

  it("goes through the SAME rollback the per-cycle rewind uses: an identical resumeSessionAt", async () => {
    // Arrange: two sessions brought to an identical outstanding-keep-alive
    // state, one settled by the ordinary per-cycle rewind (a second beat), the
    // other by the manual reset.
    const viaCadence = harness();
    await started(viaCadence);
    await realTurn(viaCadence, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(viaCadence, []);
    await keepaliveTurn(viaCadence, []);

    const viaReset = harness();
    await started(viaReset);
    await realTurn(viaReset, "turn-0", [assistantMessage("real-uuid")]);
    await keepaliveTurn(viaReset, []);
    await viaReset.engine.resetKeepalives();

    // Assert: both landed a replacement query resuming at the same anchor.
    expect(viaCadence.queries.at(-1)?.spec.resumeSessionAt).toBe("real-uuid");
    expect(viaReset.queries.at(-1)?.spec.resumeSessionAt).toBe("real-uuid");
  });
});

/**
 * THE ANCHOR, AND THE TWO DEAD UUIDS OF 2026-09-14.
 *
 * `resumeSessionAt` is declared to take an `SDKAssistantMessage.uuid`. The
 * vendor's `system:init` and `result` messages carry required uuids too, and a
 * query opened at one of those is refused — `No message found with message.uuid
 * of: 19e047a0-…` — which killed the owner's session and lost the prompt it was
 * carrying. Every case below is one shape that must never reach the vendor as a
 * rewind target, or one boundary the anchor must not cross.
 */
describe("the keep-alive rewind anchor", () => {
  it("anchors on the assistant record of a real turn", async () => {
    // Arrange.
    const h = harness();
    await started(h);

    // Act.
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await keepaliveTurn(h, []);
    await realPrompt(h, "turn-1");

    // Assert.
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("assistant-uuid");
  });

  it("never anchors on the `system:init` uuid", async () => {
    // Arrange.
    const h = harness();
    await started(h);

    // Act. An init arriving mid-turn, exactly as a resumed vendor emits one.
    await realTurn(h, "turn-0", [
      assistantMessage("assistant-uuid"),
      initMessage({ sessionId: "session-1" }),
    ]);
    await keepaliveTurn(h, []);
    await realPrompt(h, "turn-1");

    // Assert. `initMessage`'s uuid is 11111111-…; the assistant's is the anchor.
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("assistant-uuid");
  });

  it("never anchors on a `result` uuid", async () => {
    // Arrange.
    const h = harness();
    await started(h);

    // Act. The result is what ENDS the real turn, so it is the last uuid seen.
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")], "result-uuid");
    await keepaliveTurn(h, []);
    await realPrompt(h, "turn-1");

    // Assert.
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("assistant-uuid");
  });

  it("never anchors on a keep-alive turn's OWN assistant record", async () => {
    // Arrange.
    const h = harness();
    await started(h);

    // Act.
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await keepaliveTurn(h, [assistantMessage("keepalive-assistant-uuid")]);
    await realPrompt(h, "turn-1");

    // Assert.
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBe("assistant-uuid");
  });

  it("proceeds WITHOUT a rewind when the vendor compacted since the anchor", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);

    // Act.
    await h.engine.onSdkMessage(compactBoundaryMessage("boundary-uuid"));
    await keepaliveTurn(h, []);
    await realPrompt(h, "turn-1");

    // Assert. A uuid from before the cut may name no record the resume can find.
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBeUndefined();
  });

  it("proceeds WITHOUT a rewind when the vendor reset the conversation since the anchor", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);

    // Act.
    await h.engine.onSdkMessage(conversationResetMessage("reset-uuid"));
    await keepaliveTurn(h, []);
    await realPrompt(h, "turn-1");

    // Assert.
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBeUndefined();
  });

  it("does not open a second query at all when the anchor was cleared", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await h.engine.onSdkMessage(compactBoundaryMessage("boundary-uuid"));
    const before = h.queries.length;

    // Act.
    await keepaliveTurn(h, []);
    await realPrompt(h, "turn-1");

    // Assert.
    expect(h.queries.length).toBe(before);
  });
});

/**
 * THE REWIND IS SURVIVABLE.
 *
 * When the vendor refuses the anchor, the prompt the rewind was performed FOR
 * must still be delivered. It reaches the shim two ways: as an error result
 * naming the uuid, and as the child simply ending its stream having said so on
 * stderr.
 */
describe("a keep-alive rewind the vendor refuses", () => {
  /** Bring a session to the moment a rewind has just been performed. */
  async function rewound(delivered: string[]): Promise<Harness> {
    const h = harness({ drainPrompts: delivered });
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await keepaliveTurn(h, []);
    await realPrompt(h, "turn-1");
    return h;
  }

  /** The vendor's refusal, in its own words. */
  const refusal = (): SdkMessage =>
    errorResultMessage({ errors: ["No message found with message.uuid of: assistant-uuid"] });

  /** The faults standing on the session right now. */
  function standingFaults(h: Harness): conversationv1.SessionFault[] {
    const update = h.engine.pushes.diagnostics().update;
    if (update.case !== "diagnostics") throw new Error("the engine stated no diagnostics");
    const health = update.value.health;
    return health.case === "unhealthy" ? health.value.faults : [];
  }

  it("reopens the query WITHOUT a rewind", async () => {
    // Arrange.
    const delivered: string[] = [];
    const h = await rewound(delivered);

    // Act.
    await h.engine.onSdkMessage(refusal());

    // Assert.
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBeUndefined();
  });

  it("reopens it as a plain RESUME of the same conversation", async () => {
    // Arrange.
    const delivered: string[] = [];
    const h = await rewound(delivered);

    // Act.
    await h.engine.onSdkMessage(refusal());

    // Assert.
    expect(h.queries.at(-1)?.spec.binding.kind).toBe("resume");
  });

  it("RE-DELIVERS the prompt the rewind was carrying", async () => {
    // Arrange.
    const delivered: string[] = [];
    const h = await rewound(delivered);

    // Act.
    await h.engine.onSdkMessage(refusal());
    for (let attempt = 0; attempt < 50 && !delivered.slice(1).includes("go"); attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }

    // Assert. The prompt reaches the REPLACEMENT query, not only the dead one.
    expect(delivered.filter((prompt) => prompt === "go").length).toBeGreaterThanOrEqual(2);
  });

  it("raises a session fault so the footer says what happened", async () => {
    // Arrange.
    const delivered: string[] = [];
    const h = await rewound(delivered);

    // Act.
    await h.engine.onSdkMessage(refusal());

    // Assert.
    expect(standingFaults(h).map((fault) => fault.kind.case)).toContain("keepaliveFailed");
  });

  it("names the refused anchor in the fault's detail", async () => {
    // Arrange.
    const delivered: string[] = [];
    const h = await rewound(delivered);

    // Act.
    await h.engine.onSdkMessage(refusal());

    // Assert.
    expect(standingFaults(h).some((fault) => fault.detail.includes("assistant-uuid"))).toBe(true);
  });

  it("does NOT report the session's query as dead", async () => {
    // Arrange.
    const delivered: string[] = [];
    const h = await rewound(delivered);

    // Act.
    await h.engine.onSdkMessage(refusal());

    // Assert.
    expect(standingFaults(h).map((fault) => fault.kind.case)).not.toContain("vendorQueryFailed");
  });

  it("DROPS the anchor, so the prompt after it rewinds nowhere", async () => {
    // Arrange.
    const delivered: string[] = [];
    const h = await rewound(delivered);
    await h.engine.onSdkMessage(refusal());

    // Act.
    await keepaliveTurn(h, []);
    await realPrompt(h, "turn-2");

    // Assert.
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBeUndefined();
  });

  it("falls back to a plain resume when the rewind's query never starts", async () => {
    // Arrange. Creation 1 is the rewind's; creation 0 opened the session.
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered, createQueryFailsAt: 1 });
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await keepaliveTurn(h, []);

    // Act.
    await realPrompt(h, "turn-1");

    // Assert.
    expect(h.queries.at(-1)?.spec.resumeSessionAt).toBeUndefined();
  });

  it("DELIVERS the prompt on that plain resume", async () => {
    // Arrange.
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered, createQueryFailsAt: 1 });
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await keepaliveTurn(h, []);

    // Act.
    await realPrompt(h, "turn-1");
    for (let attempt = 0; attempt < 50 && !delivered.includes("go"); attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }

    // Assert.
    expect(delivered).toContain("go");
  });
});

describe("SetSessionModel", () => {
  it("refuses when no session has been started", async () => {
    const h = harness();

    const response = await h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "m" }),
      }),
    );

    expect(response.result.case === "failure" ? response.result.value.cause.case : undefined).toBe(
      "noSession",
    );
  });

  it("refuses a model the catalog does not carry", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.models = [{ value: "claude-opus-5", displayName: "O", description: "d" }];
      },
    });
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);
    first.query.emit(
      initMessage({ sessionId: first.spec.binding.kind === "fresh" ? first.spec.binding.sessionId : "" }),
    );
    await pending;

    const response = await h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "not-a-model" }),
      }),
    );

    expect(response.result.case === "failure" ? response.result.value.cause.case : undefined).toBe(
      "modelNotInCatalog",
    );
  });

  it.each([
    { name: "its value", model: "opus" },
    { name: "its resolved model", model: "claude-opus-5-5" },
  ])("applies a model the catalog names by $name", async ({ model }) => {
    // Arrange: a catalog whose one row is an alias resolving to a pinned id.
    const h = harness({
      onQueryCreated: (query) => {
        query.models = [{ value: "opus", displayName: "O", description: "d", resolvedModel: "claude-opus-5-5" }];
      },
    });
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);
    first.query.emit(
      initMessage({ sessionId: first.spec.binding.kind === "fresh" ? first.spec.binding.sessionId : "" }),
    );
    await pending;

    // Act.
    const response = await h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: model }),
      }),
    );

    // Assert.
    expect(response.result.case).toBe("success");
    expect(h.queries[0]?.query.calls).toContain(`setModel:${model}`);
  });

  it("applies the model immediately when no turn is open", async () => {
    const h = harness();
    await started(h);

    await h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-sonnet-5" }),
      }),
    );

    expect(h.queries[0]?.query.calls).toContain("setModel:claude-sonnet-5");
  });

  it("DEFERS the model to the turn boundary while a turn is open", async () => {
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );

    // NOT AWAITED: the call itself does not resolve until the turn boundary
    // (B4), because an ack while the running turn still answers on the old
    // model would be contradicted by that turn's own context_usage.
    const pending = h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-sonnet-5" }),
      }),
    );
    await new Promise((resolve) => setImmediate(resolve));

    expect(h.queries[0]?.query.calls).not.toContain("setModel:claude-sonnet-5");
    h.queries[0]?.query.emit(resultMessage());
    await pending;
  });

  it("does not RESOLVE the call until the turn ends (B4)", async () => {
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );

    let settled = false;
    const pending = h.engine
      .setSessionModel(
        create(shimv1.SetSessionModelRequestSchema, {
          model: create(conversationv1.AgentModelSchema, { name: "claude-sonnet-5" }),
        }),
      )
      .then((response) => {
        settled = true;
        return response;
      });
    await new Promise((resolve) => setImmediate(resolve));

    expect(settled).toBe(false);
    h.queries[0]?.query.emit(resultMessage());
    await pending;
  });

  it("answers a call still waiting on a turn boundary when the session stands down", async () => {
    // Leaving the daemon holding a promise nothing can settle is worse than
    // telling it the change did not land.
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    const pending = h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-sonnet-5" }),
      }),
    );

    await h.engine.standDown("KillSession");

    expect((await pending).result.case).toBe("failure");
  });

  it("applies the deferred model once the turn ends", async () => {
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    const pending = h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-sonnet-5" }),
      }),
    );

    h.queries[0]?.query.emit(resultMessage());
    await pending;

    expect(h.queries[0]?.query.calls).toContain("setModel:claude-sonnet-5");
  });

  it("REFUSES a switch above the caller's cold threshold", async () => {
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    const response = await h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-sonnet-5" }),
        coldThresholdTokens: 100n,
      }),
    );

    expect(response.result.case === "failure" ? response.result.value.cause.case : undefined).toBe("cold");
  });

  it("ALLOWS a switch under the cold-gate floor, even at a threshold of zero", async () => {
    // The floor is the owner's, not the caller's: a threshold of 0 asks for a
    // gate on every switch, and at or under 150,000 tokens there is no gate to give.
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [smallAssistantLine()]);
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    const response = await h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-sonnet-5" }),
        coldThresholdTokens: 0n,
      }),
    );

    expect(response.result.case).toBe("success");
  });
});

describe("SetSessionEffort", () => {
  /** A request for `effort`. */
  function effortRequest(effort: conversationv1.AgentEffortLevel): shimv1.SetSessionEffortRequest {
    return create(shimv1.SetSessionEffortRequestSchema, { effort });
  }

  /** A harness whose catalog states `levels` for the model the init names. */
  function catalogHarness(supportsEffort: boolean, levels: ("low" | "medium" | "high" | "xhigh" | "max")[]): Harness {
    return harness({
      onQueryCreated: (query) => {
        query.models = [
          { value: "claude-opus-5", displayName: "O", description: "d", supportsEffort, supportedEffortLevels: levels },
        ];
      },
    });
  }

  /** Open a turn so a change has a boundary to wait for. */
  async function openTurn(h: Harness): Promise<void> {
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
  }

  /** The failure arm's cause, or undefined on success. */
  function causeOf(response: shimv1.SetSessionEffortResponse): string | undefined {
    return response.result.case === "failure" ? response.result.value.cause.case : undefined;
  }

  it("refuses when no session has been started", async () => {
    // Arrange.
    const h = harness();

    // Act.
    const response = await h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.HIGH));

    // Assert.
    expect(causeOf(response)).toBe("noSession");
  });

  it("refuses a level when the model in effect takes no effort level", async () => {
    // Arrange.
    const h = catalogHarness(false, []);
    await started(h);

    // Act.
    const response = await h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.HIGH));

    // Assert.
    expect(causeOf(response)).toBe("notSupported");
  });

  it("refuses a level the model in effect does not list", async () => {
    // Arrange.
    const h = catalogHarness(true, ["low", "medium", "high"]);
    await started(h);

    // Act.
    const response = await h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.MAX));

    // Assert.
    expect(causeOf(response)).toBe("notSupported");
  });

  it("asks the vendor nothing when it refuses a level", async () => {
    // Arrange.
    const h = catalogHarness(true, ["low"]);
    await started(h);

    // Act.
    await h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.MAX));

    // Assert.
    expect(h.queries[0]?.query.calls.some((call) => call.startsWith("applyFlagSettings"))).toBe(false);
  });

  it("records the refusal with the level and the model in effect", async () => {
    // Arrange.
    const h = catalogHarness(true, ["low"]);
    await started(h);
    const before = logSinkMark();

    // Act.
    await h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.MAX));

    // Assert.
    const context = logContextFor(before, "refused SetSessionEffort");
    expect([context?.effort, context?.model]).toEqual(["MAX", "claude-opus-5"]);
  });

  it("records the vendor's refusal with its cause", async () => {
    // Arrange.
    const h = harness({
      onQueryCreated: (query) => {
        query.applyFlagSettingsRejects = new Error("flag layer closed");
      },
    });
    await started(h);
    const before = logSinkMark();

    // Act.
    await h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.HIGH));

    // Assert.
    expect(logContextFor(before, "the vendor refused the effort change")?.cause).toBe("flag layer closed");
  });

  it("applies a listed level through the vendor's flag layer when no turn is open", async () => {
    // Arrange.
    const h = catalogHarness(true, ["low", "medium", "high"]);
    await started(h);

    // Act.
    await h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.MEDIUM));

    // Assert.
    expect(h.queries[0]?.query.calls).toContain("applyFlagSettings:effortLevel=medium");
  });

  it("answers success carrying the level now in effect", async () => {
    // Arrange.
    const h = catalogHarness(true, ["low", "medium", "high"]);
    await started(h);

    // Act.
    const response = await h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.LOW));

    // Assert.
    expect(
      response.result.case === "success" ? response.result.value.effortChanged?.effectiveEffort : undefined,
    ).toBe(conversationv1.AgentEffortLevel.LOW);
  });

  it("leaves the decision to the vendor when the catalog states nothing about the model", async () => {
    // Arrange.
    const h = harness();
    await started(h);

    // Act.
    const response = await h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.XHIGH));

    // Assert.
    expect(response.result.case).toBe("success");
  });

  it("answers vendor_refused when the vendor rejects the flag settings", async () => {
    // Arrange.
    const h = harness({
      onQueryCreated: (query) => {
        query.applyFlagSettingsRejects = new Error("no");
      },
    });
    await started(h);

    // Act.
    const response = await h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.HIGH));

    // Assert.
    expect(causeOf(response)).toBe("vendorRefused");
  });

  it("DEFERS the level to the turn boundary while a turn is open", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await openTurn(h);

    // Act.
    const pending = h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.HIGH));
    await new Promise((resolve) => setImmediate(resolve));

    // Assert.
    expect(h.queries[0]?.query.calls).not.toContain("applyFlagSettings:effortLevel=high");
    h.queries[0]?.query.emit(resultMessage());
    await pending;
  });

  it("does not RESOLVE the call until the turn ends", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await openTurn(h);
    let settled = false;

    // Act.
    const pending = h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.HIGH)).then((response) => {
      settled = true;
      return response;
    });
    await new Promise((resolve) => setImmediate(resolve));

    // Assert.
    expect(settled).toBe(false);
    h.queries[0]?.query.emit(resultMessage());
    await pending;
  });

  it("applies the deferred level once the turn ends", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await openTurn(h);
    const pending = h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.HIGH));

    // Act.
    h.queries[0]?.query.emit(resultMessage());
    const response = await pending;

    // Assert.
    expect(response.result.case).toBe("success");
    expect(h.queries[0]?.query.calls).toContain("applyFlagSettings:effortLevel=high");
  });

  it("refuses the first of two calls during one turn, which the second replaced", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await openTurn(h);
    const first = h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.LOW));

    // Act.
    const second = h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.HIGH));
    h.queries[0]?.query.emit(resultMessage());

    // Assert.
    expect(causeOf(await first)).toBe("vendorRefused");
    expect((await second).result.case).toBe("success");
  });

  it("applies a deferred model before a deferred level at the same boundary", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await openTurn(h);
    const model = h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-sonnet-5" }),
      }),
    );
    const effort = h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.HIGH));

    // Act.
    h.queries[0]?.query.emit(resultMessage());
    await Promise.all([model, effort]);

    // Assert.
    const calls = h.queries[0]?.query.calls ?? [];
    expect(calls.indexOf("setModel:claude-sonnet-5")).toBeLessThan(calls.indexOf("applyFlagSettings:effortLevel=high"));
  });

  it("answers a call still waiting on a turn boundary when the session stands down", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await openTurn(h);
    const pending = h.engine.setSessionEffort(effortRequest(conversationv1.AgentEffortLevel.HIGH));

    // Act.
    await h.engine.standDown("KillSession");

    // Assert.
    expect(causeOf(await pending)).toBe("vendorRefused");
  });
});

describe("SetSessionPermissionMode", () => {
  it("refuses when no session has been started", async () => {
    const h = harness();

    const response = await h.engine.setSessionPermissionMode(
      create(shimv1.SetSessionPermissionModeRequestSchema, {
        permissionMode: create(conversationv1.AgentPermissionModeSchema, {
          mode: { case: "plan", value: create(conversationv1.AgentPermissionModePlanSchema, {}) },
        }),
      }),
    );

    expect(response.result.case === "failure" ? response.result.value.kind.case : undefined).toBe(
      "noSession",
    );
  });

  it("sets the vendor's mode", async () => {
    const h = harness();
    await started(h);

    await h.engine.setSessionPermissionMode(
      create(shimv1.SetSessionPermissionModeRequestSchema, {
        permissionMode: create(conversationv1.AgentPermissionModeSchema, {
          mode: { case: "plan", value: create(conversationv1.AgentPermissionModePlanSchema, {}) },
        }),
      }),
    );

    expect(h.queries[0]?.query.calls).toContain("setPermissionMode:plan");
  });

  it("surfaces a vendor refusal rather than reporting a mode that is not in force", async () => {
    const h = harness();
    await started(h);
    const query = h.queries[0]?.query;
    if (query === undefined) throw new Error("no query");
    query.setPermissionModeRejects = new Error("the binary said no");

    const response = await h.engine.setSessionPermissionMode(
      create(shimv1.SetSessionPermissionModeRequestSchema, {
        permissionMode: create(conversationv1.AgentPermissionModeSchema, {
          mode: { case: "plan", value: create(conversationv1.AgentPermissionModePlanSchema, {}) },
        }),
      }),
    );

    expect(response.result.case === "failure" ? response.result.value.kind.case : undefined).toBe(
      "vendorRefused",
    );
  });
});

describe("SendKeepalive", () => {
  const request = (): shimv1.SendKeepaliveRequest => create(shimv1.SendKeepaliveRequestSchema, {});

  /** The response's arm path, e.g. `success.sent` or `error.noSession`. */
  function armOf(response: shimv1.SendKeepaliveResponse): string {
    switch (response.result.case) {
      case "success":
        return response.result.value.outcome.case === "skipped"
          ? `success.skipped.${String(response.result.value.outcome.value.reason.case)}`
          : `success.${String(response.result.value.outcome.case)}`;
      case "error":
        return `error.${String(response.result.value.kind.case)}`;
      default:
        return "unset";
    }
  }

  it("refuses when no session has been started", async () => {
    // Arrange
    const h = harness();

    // Act
    const response = await h.engine.sendKeepalive(request());

    // Assert
    expect(armOf(response)).toBe("error.noSession");
  });

  it("records the refusal when no session has been started", async () => {
    // Arrange
    const h = harness();
    const before = logSinkMark();

    // Act
    await h.engine.sendKeepalive(request());

    // Assert
    expect(logRecordsSince(before).map((record) => record.message)).toContain(
      "refused SendKeepalive: no session is open",
    );
  });

  it("submits a keep-alive on an idle session", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);

    // Act
    const response = await h.engine.sendKeepalive(request());
    await drainTurns();

    // Assert
    expect([armOf(response), sendKinds(sends)]).toEqual(["success.sent", ["keepalive"]]);
  });

  it("submits a keep-alive on a held session and leaves it held", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);

    // Act
    const response = await h.engine.sendKeepalive(request());
    await drainTurns();
    await h.engine.onSdkMessage(answering(h, resultMessage("ka-result")));

    // Assert
    expect([armOf(response), sendKinds(sends), h.scheduler.pendingTimeout()]).toEqual([
      "success.sent",
      ["keepalive"],
      undefined,
    ]);
  });

  it("skips while a keep-alive is already in flight, naming the main agent busy", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.sendKeepalive(request());

    // Act
    const response = await h.engine.sendKeepalive(request());

    // Assert
    expect(armOf(response)).toBe("success.skipped.mainAgentBusy");
  });

  it("records the skip with its reason", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.sendKeepalive(request());
    const before = logSinkMark();

    // Act
    await h.engine.sendKeepalive(request());

    // Assert
    const record = logRecordsSince(before).find((entry) => entry.message === "SendKeepalive sent no keep-alive");
    expect(record?.context.kind).toBe("busy");
  });

  it("answers submit_failed when the keep-alive cannot be submitted", async () => {
    // Arrange: a keep-alive already in the transcript, so the next one owes a
    // rewind, and the rewind's replacement query cannot be created.
    const h = harness({ createQueryFailsFrom: 1 });
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await keepaliveTurn(h, []);

    // Act
    const response = await h.engine.sendKeepalive(request());

    // Assert
    expect(armOf(response)).toBe("error.submitFailed");
  });

  it("raises the keep-alive fault when the keep-alive cannot be submitted", async () => {
    // Arrange
    const h = harness({ createQueryFailsFrom: 1 });
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await keepaliveTurn(h, []);

    // Act
    await h.engine.sendKeepalive(request());

    // Assert
    const update = h.engine.pushes.diagnostics().update;
    const faults =
      update.case === "diagnostics" && update.value.health.case === "unhealthy" ? update.value.health.value.faults : [];
    expect(faults.map((fault) => fault.kind.case)).toContain("keepaliveFailed");
  });
});

describe("Hibernate", () => {
  it("refuses when no session has been started", async () => {
    const h = harness();

    const response = await h.engine.hibernate(create(shimv1.HibernateRequestSchema, {}));

    expect(response.result.case === "error" ? response.result.value.kind.case : undefined).toBe(
      "noSession",
    );
  });

  it("REFUSES while a turn is in flight", async () => {
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );

    const response = await h.engine.hibernate(create(shimv1.HibernateRequestSchema, {}));

    expect(response.result.case === "error" ? response.result.value.kind.case : undefined).toBe(
      "turnInFlight",
    );
  });

  it("acks even when the session has no transcript on disk", async () => {
    // NOTHING IS READ ANY MORE. While the directive compacted, a session with
    // no transcript was a refusal, because there was nothing to summarize.
    // Stopping a shim needs no transcript at all.
    const h = harness();
    await started(h);

    const response = await h.engine.hibernate(create(shimv1.HibernateRequestSchema, {}));

    expect(response.result.case).toBe("success");
  });

  it("acks WITHOUT asking the vendor for anything", async () => {
    // THE INVARIANT OF THE OWNER'S RULING (2026-09-20). Hibernation stops the
    // shim to free its memory and does nothing else: no summary turn, no
    // throwaway query, no rewritten transcript. The query count is the whole
    // assertion -- a compaction cannot happen without one.
    const h = await hibernatable();
    const queriesBefore = h.queries.length;

    const response = await h.engine.hibernate(create(shimv1.HibernateRequestSchema, {}));

    expect([response.result.case, h.queries.length]).toEqual(["success", queriesBefore]);
  });

  it("acks a second directive the same way, still without a vendor turn", async () => {
    // THE LOOP THAT IS NOW IMPOSSIBLE. A sweep pass that did not stand the
    // shim down asks again five minutes later; while the directive compacted,
    // that ask could buy a second summary turn. It can no longer buy anything.
    const h = await hibernatable();
    await h.engine.hibernate(create(shimv1.HibernateRequestSchema, {}));
    const queriesAfterTheFirst = h.queries.length;

    const response = await h.engine.hibernate(create(shimv1.HibernateRequestSchema, {}));

    expect([response.result.case, h.queries.length]).toEqual(["success", queriesAfterTheFirst]);
  });

  it("lets KillSession finish after a hibernation", async () => {
    // THE HANG THIS GUARDS. The teardown awaits `loop`, and a hibernation that
    // left a query of its own behind made that the WRONG loop -- a promise
    // nothing the teardown does can settle, so KillSession never returned.
    const h = await hibernatable();
    await h.engine.hibernate(create(shimv1.HibernateRequestSchema, {}));

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(response.result.case === "success" ? response.result.value.closed?.how.case : undefined).toBe(
      "idle",
    );
  });
});

describe("Hibernate and KillSession share one stand-down judgement", () => {
  it("refuses Hibernate over live detached work, naming it", async () => {
    // THE ACK IS KILLSESSION'S JUDGEMENT. The daemon stands an acked shim down
    // with an unforced KillSession, which refuses over live work, so an ack
    // over a live shell was answered by a refused kill (2026-11-28T01:39:15Z).
    const h = harness();
    await started(h);
    await vendorRunsLive(h, "toolu_live", "local_bash");

    const response = await h.engine.hibernate(create(shimv1.HibernateRequestSchema, {}));
    const kind = response.result.case === "error" ? response.result.value.kind : undefined;

    expect([kind?.case, kind?.case === "live" ? kind.value.liveWork.length : -1]).toEqual(["live", 1]);
  });

  it("refuses the unforced KillSession that a live Hibernate refusal predicts", async () => {
    const h = harness();
    await started(h);
    await vendorRunsLive(h, "toolu_live", "local_bash");

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(response.result.case === "failure" ? response.result.value.cause.case : undefined).toBe("live");
  });
});

describe("a vendor that exits under an ordered stand-down", () => {
  /**
   * THE PRODUCTION SHAPE. The daemon's SIGTERM reaches the shim's whole
   * process group, so the vendor child exits 143 while the shim's teardown is
   * asking it to interrupt: the child's exit is noted, the interrupt rejects,
   * and the message loop's read fails with the same cause.
   */
  async function standsDownAsTheVendorExits(): Promise<{ h: Harness; before: number; faults: string[] }> {
    const cause = "Claude Code process exited with code 143";
    const h = harness({
      onQueryCreated: (query) => {
        query.interrupt = () => {
          h.queries[0]?.spec.onChildExit?.({ code: 143, signal: null });
          query.fail(new Error(cause));
          return Promise.reject(new Error(cause));
        };
      },
    });
    await started(h);
    // Live work, because an idle vendor is asked no interrupt at all.
    await vendorRunsLive(h, "toolu_live", "local_bash");
    const before = logSinkMark();
    const faults = await faultDetailsWhile(h, async () => {
      await h.engine.standDown("SIGTERM");
      for (let attempt = 0; attempt < 50; attempt++) {
        await new Promise((resolve) => setImmediate(resolve));
      }
    });
    return { h, before, faults };
  }

  it("records no session fault", async () => {
    const { faults } = await standsDownAsTheVendorExits();

    expect(faults.filter((detail) => detail.includes("exited with code 143"))).toEqual([]);
  });

  it("records the query's end as the stand-down's, at info", async () => {
    const { before } = await standsDownAsTheVendorExits();

    expect([
      logLevelFor(before, "the vendor query ended under the session's stand-down"),
      logLevelFor(before, "the vendor query is gone"),
    ]).toEqual(["info", undefined]);
  });

  it("reads the rejected interrupt as a vendor already gone, at info", async () => {
    const { before } = await standsDownAsTheVendorExits();

    expect([
      logLevelFor(before, "the vendor child had already ended"),
      logLevelFor(before, "refused the interrupt during teardown"),
    ]).toEqual(["info", undefined]);
  });
});

describe("the teardown's waits are bounded", () => {
  it("finishes KillSession when the vendor's message loop never ends after the close", async () => {
    // THE HANG THIS GUARDS. `close()` is the vendor's end-of-stream signal, not
    // a guarantee: a loop still parked in the iterator afterwards must not be
    // the reason a stand-down never returns.
    const h = harness({ closeLeavesStreamOpen: true, watcherConclusionBudgetMs: 5 });
    await started(h);

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(response.result.case === "success" ? response.result.value.closed?.how.case : undefined).toBe(
      "idle",
    );
  });

  it("ends the message loop at the close even when the vendor's stream stays open", async () => {
    // Arrange: the loop waits on a vendor iterator the close never ends.
    const h = harness({ closeLeavesStreamOpen: true, watcherConclusionBudgetMs: 5 });
    await started(h);
    const mark = logSinkMark();

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    const records = logRecordsSince(mark);
    expect([
      records.some((entry) => entry.message.startsWith("the vendor message loop did not end within its budget")),
      records.some((entry) => entry.message === "the shim let the query go; its message loop reads no more of it"),
    ]).toEqual([false, true]);
  });

  it("still reads a message the vendor sent before the shim let the query go", async () => {
    // Arrange: a message is already on its way when the teardown begins.
    const h = harness({ closeLeavesStreamOpen: true, watcherConclusionBudgetMs: 5 });
    await started(h);
    const query = (await untilQuery(h, 0)).query;
    const before = h.fold.seen.length;
    query.emit(hookResponse({ uuid: "00000000-0000-4000-8000-00000000000c" }));

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    expect(h.fold.seen.length).toBe(before + 1);
  });

  it("names where the message loop was parked when it outlives its budget after the close", async () => {
    // Arrange: the loop is held by the store writer's backpressure, which the
    // close does not end.
    const h = harness({ watcherConclusionBudgetMs: 5 });
    await started(h);
    h.persistence.backlog = new Promise<void>(() => undefined);
    const query = (await untilQuery(h, 0)).query;
    query.emit(hookResponse({ uuid: "00000000-0000-4000-8000-00000000000a" }));
    await settledUntil(() => h.persistence.writableWaits >= 1);
    const mark = logSinkMark();

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    const record = logRecordsSince(mark).find((entry) =>
      entry.message.startsWith("the vendor message loop did not end within its budget"),
    );
    expect([record?.level, record?.context?.parked_at, typeof record?.context?.parked_ms]).toEqual([
      "error",
      "backpressure",
      "number",
    ]);
  });

  it("finishes KillSession when the store never answers the head read a watcher's conclusion needs", async () => {
    const h = harness({ watcherConclusionBudgetMs: 5 });
    await started(h);
    h.persistence.standingTail = true;
    const watching = h.engine.watchAgent(
      create(shimv1.WatchAgentRequestSchema, {}),
    )[Symbol.asyncIterator]();
    await watching.next();
    h.persistence.openHangs = true;

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(response.result.case === "success" ? response.result.value.closed?.how.case : undefined).toBe(
      "idle",
    );
  });
});

describe("the teardown's vendor half is bounded", () => {
  /** A detached shell the vendor started, live in the table. */
  async function liveShell(h: Harness, taskId: string, toolUseId: string): Promise<void> {
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: taskId,
      tool_use_id: toolUseId,
      task_type: "local_bash",
      description: "sleep 600",
      uuid: `00000000-0000-4000-8000-${taskId.padStart(12, "0")}`,
      session_id: "s",
    } as never);
  }

  /** The KillSession's closing arm, or undefined for a refusal. */
  function closedHow(response: shimv1.KillSessionResponse): string | undefined {
    return response.result.case === "success" ? response.result.value.closed?.how.case : undefined;
  }

  it("asks an idle vendor to interrupt nothing", async () => {
    // Arrange: nothing open, nothing live; an interrupt would hang.
    let interrupts = 0;
    const h = harness({
      watcherConclusionBudgetMs: 5,
      onQueryCreated: (query) => {
        query.interrupt = () => {
          interrupts += 1;
          return new Promise(() => undefined);
        };
      },
    });
    await started(h);
    const mark = logSinkMark();

    // Act
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    const errors = logRecordsSince(mark).filter((entry) => entry.level === "error" || entry.level === "warn");
    expect([closedHow(response), interrupts, errors]).toEqual(["idle", 0, []]);
  });

  it("still interrupts a vendor that holds live work", async () => {
    // Arrange
    const h = harness({ watcherConclusionBudgetMs: 5 });
    await started(h);
    await liveShell(h, "t01", "toolu_live");

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    // Assert
    expect(h.queries[0]?.query.calls.includes("interrupt")).toBe(true);
  });

  it("answers a forced KillSession when the vendor never answers the interrupt", async () => {
    // Arrange
    const h = harness({
      watcherConclusionBudgetMs: 5,
      onQueryCreated: (query) => {
        query.interrupt = () => new Promise(() => undefined);
      },
    });
    await started(h);
    await liveShell(h, "t01", "toolu_hung_interrupt");

    // Act
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    // Assert
    expect(closedHow(response)).toBe("forced");
  });

  it("closes a live shell run when the vendor never answers the interrupt", async () => {
    // Arrange
    const h = harness({
      watcherConclusionBudgetMs: 5,
      onQueryCreated: (query) => {
        query.interrupt = () => new Promise(() => undefined);
      },
    });
    await started(h);
    await liveShell(h, "t01", "toolu_hung_interrupt");

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    // Assert
    expect(
      h.persistence.buffered.some((entry) => entry.upsertKey === "bash:toolu_hung_interrupt:terminal"),
    ).toBe(true);
  });

  it("answers a forced KillSession when the vendor never answers a task's stop", async () => {
    // Arrange
    const h = harness({
      watcherConclusionBudgetMs: 5,
      onQueryCreated: (query) => {
        query.stopTask = () => new Promise(() => undefined);
      },
    });
    await started(h);
    await liveShell(h, "t01", "toolu_hung_stop");

    // Act
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    // Assert
    expect(closedHow(response)).toBe("forced");
  });

  it("closes a live shell run whose stop the vendor never answers", async () => {
    // Arrange
    const h = harness({
      watcherConclusionBudgetMs: 5,
      onQueryCreated: (query) => {
        query.stopTask = () => new Promise(() => undefined);
      },
    });
    await started(h);
    await liveShell(h, "t01", "toolu_hung_stop");

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    // Assert
    expect(
      h.persistence.buffered.some((entry) => entry.upsertKey === "bash:toolu_hung_stop:terminal"),
    ).toBe(true);
  });

  it("asks every task to stop even when the vendor never answers the first", async () => {
    // Arrange: the first stop hangs; the second must still be asked.
    const asked: string[] = [];
    const h = harness({
      watcherConclusionBudgetMs: 5,
      onQueryCreated: (query) => {
        query.stopTask = (taskId: string) => {
          asked.push(taskId);
          return taskId === "t01" ? new Promise(() => undefined) : Promise.resolve();
        };
      },
    });
    await started(h);
    await liveShell(h, "t01", "toolu_first");
    await liveShell(h, "t02", "toolu_second");

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    // Assert
    expect(asked).toEqual(["t01", "t02"]);
  });

  it("ends the open turn as a host shutdown when the vendor never answers the interrupt", async () => {
    // Arrange
    const h = harness({
      watcherConclusionBudgetMs: 5,
      onQueryCreated: (query) => {
        query.interrupt = () => new Promise(() => undefined);
      },
    });
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    // Assert
    expect(
      h.persistence.buffered.some(
        (entry) =>
          entry.turn?.value === "turn-1" &&
          entry.source.discriminator === "agent_frame.success.interrupted.host_shutdown",
      ),
    ).toBe(true);
  });

  it("sends no stops when the vendor answers the interrupt only after the budget", async () => {
    // Arrange: the interrupt answers when the test says so, after the
    // stand-down has moved on.
    let answer: () => void = () => undefined;
    const asked: string[] = [];
    const h = harness({
      watcherConclusionBudgetMs: 5,
      onQueryCreated: (query) => {
        query.interrupt = () =>
          new Promise((resolve) => {
            answer = () => resolve(undefined);
          });
        query.stopTask = (taskId: string) => {
          asked.push(taskId);
          return Promise.resolve();
        };
      },
    });
    await started(h);
    await liveShell(h, "t01", "toolu_late");
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    // Act
    answer();
    await new Promise((resolve) => setImmediate(resolve));

    // Assert
    expect(asked).toEqual([]);
  });
});

describe("the record plane's faults", () => {
  it("restates the diagnostics as unhealthy when the store raises a fault", async () => {
    // The record plane's faults are the SESSION's: nothing subscribing to them
    // meant a store outage was visible only in the shim's own log while the
    // daemon's diagnostics stayed healthy.
    const h = harness();
    await started(h);
    const before = h.engine.pushes.faultCount;

    h.persistence.raiseFault("the store is down");

    expect(h.engine.pushes.faultCount).toBe(before + 1);
  });

  it("carries a degraded window the record plane opened into the diagnostics", async () => {
    const h = harness();
    await started(h);

    h.persistence.raiseDegradedWindow("the store is down");

    const update = h.engine.pushes.diagnostics().update;
    expect(update.case === "diagnostics" ? update.value.degradedWindows.length : 0).toBe(1);
  });
});

describe("KillSession", () => {
  it("refuses when no session has been started", async () => {
    const h = harness();

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(response.result.case === "failure" ? response.result.value.cause.case : undefined).toBe(
      "noSession",
    );
  });

  it("closes an idle session as idle", async () => {
    const h = harness();
    await started(h);

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(response.result.case === "success" ? response.result.value.closed?.how.case : undefined).toBe(
      "idle",
    );
  });

  it("ends the process with 0 once an idle session is closed", async () => {
    // KillSession is a PROCESS-level verb: the session it ends is the only one
    // this shim will serve, so a shim that kept serving would hold its socket
    // and its workspace lock against the next spawn.
    const h = harness();
    await started(h);

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(h.exits).toEqual([0]);
  });

  it("ends the process with 1 when the store never acked some rows", async () => {
    // A23: reporting 0 would tell the daemon the session ended in good order
    // when part of the conversation never landed.
    const h = harness();
    await started(h);
    h.persistence.lostRows = 3;

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(h.exits).toEqual([1]);
  });

  it("does NOT end the process on a refused kill", async () => {
    const h = harness();

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(h.exits).toEqual([]);
  });

  it("REFUSES while a turn is in flight and force was not set", async () => {
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(response.result.case === "failure" ? response.result.value.cause.case : undefined).toBe("live");
  });

  it("NAMES the turn it refused over", async () => {
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));
    const failure = response.result.case === "failure" ? response.result.value : undefined;
    expect(
      failure?.cause.case === "live" ? failure.cause.value.turnInFlight?.value : undefined,
    ).toBe("turn-1");
  });

  it("names the interrupted turn when forced", async () => {
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );

    const response = await h.engine.killSession(
      create(shimv1.KillSessionRequestSchema, { force: true }),
    );
    const killed = response.result.case === "success" ? response.result.value.closed : undefined;
    expect(
      killed?.how.case === "forced" ? killed.how.value.interruptedTurn?.value : undefined,
    ).toBe("turn-1");
  });

  it("FLUSHES every buffered write before answering", async () => {
    const h = harness();
    await started(h);

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(h.persistence.flushes).toBe(1);
  });

  it("releases BOTH kernel claims", async () => {
    // The session claim and the workspace claim are both taken by StartSession
    // and both belong to the session, so a kill that kept either would leave a
    // dead conversation owning a lock the next shim probes.
    const h = harness();
    await started(h);

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(h.released).toEqual([...h.locks, `workspace:${h.cwd}`]);
  });
});

describe("standing down", () => {
  it("resolves every pending permission callback as DENIED first", async () => {
    // An unresolved canUseTool promise wedges the vendor process outright.
    const h = harness();
    await started(h);
    const spec = h.queries[0]?.spec;
    if (spec === undefined) throw new Error("no query");
    const pending = spec.canUseTool("Bash", {}, {
      signal: new AbortController().signal,
      toolUseID: "toolu_1",
      requestId: "r",
    });
    await Promise.resolve();

    await h.engine.standDown("SIGTERM");

    expect(await pending).toEqual({ behavior: "deny", message: "SIGTERM" });
  });

  it("closes the query", async () => {
    const h = harness();
    await started(h);

    await h.engine.standDown("SIGTERM");

    expect(h.queries[0]?.query.calls).toContain("close");
  });

  it("ends every WatchSession stream", async () => {
    const h = harness();
    await started(h);
    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[
      Symbol.asyncIterator
    ]();
    await iterator.next();

    await h.engine.standDown("SIGTERM");

    // The stream TERMINATES; the frames already queued for this consumer are
    // still delivered, because a fact the shim stated is not un-stated by the
    // shim going away.
    for (let index = 0; index < 32; index++) {
      const step = await iterator.next();
      if (step.done === true) {
        expect(step.done).toBe(true);
        return;
      }
    }
    throw new Error("the WatchSession stream did not terminate after the stand-down");
  });

  it("is idempotent, so a second SIGTERM cannot double-release either lock", async () => {
    const h = harness();
    await started(h);

    await h.engine.standDown("SIGTERM");
    await h.engine.standDown("SIGTERM");

    expect(h.released).toEqual([...h.locks, `workspace:${h.cwd}`]);
  });
});

describe("WatchSession", () => {
  /** The arm names of the first `count` frames of a fresh watch. */
  async function frames(h: Harness, count: number): Promise<string[]> {
    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[
      Symbol.asyncIterator
    ]();
    const seen: string[] = [];
    for (let taken = 0; taken < count; taken++) {
      const next = await iterator.next();
      if (next.done === true) break;
      const frame = next.value.frame;
      seen.push(frame.case === "update" ? `update.${frame.value.update.case ?? "unset"}` : (frame.case ?? "unset"));
    }
    await iterator.return?.();
    return seen;
  }

  it("delivers diagnostics as its FIRST frame", async () => {
    const h = harness();

    expect((await frames(h, 1))[0]).toBe("update.diagnostics");
  });

  it("re-announces nothing before a session has started", async () => {
    // There is no opening to re-state, and the diagnostics already said so.
    // A second frame is pushed so the assertion reads a real frame rather than
    // waiting out a stream that would correctly never produce one.
    const h = harness();
    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[
      Symbol.asyncIterator
    ]();
    await iterator.next();
    h.engine.pushes.push(
      create(conversationv1.SessionUpdateSchema, {
        update: {
          case: "queryDied",
          value: create(conversationv1.SessionQueryDiedSchema, {}),
        },
      }),
    );

    const second = await nextPush(iterator);
    await iterator.return?.();

    expect(second.frame.case).toBe("update");
  });

  it("re-announces the session's opening right AFTER the diagnostics", async () => {
    // Landing 7: a daemon adopting an already-started shim attaches purely.
    const h = harness();
    await started(h);

    expect((await frames(h, 2))[1]).toBe("sessionStarted");
  });

  it("re-announces a DEAD query after the opening, to a watch opened after the death", async () => {
    // A daemon adopting this shim after its query died must learn the session
    // cannot take a prompt from the typed fact, not from a refused StartTurn.
    const h = harness();
    await started(h);
    h.queries[0]?.query.end();
    await new Promise((resolve) => setImmediate(resolve));

    expect(await frames(h, 3)).toEqual(["update.diagnostics", "sessionStarted", "update.queryDied"]);
  });

  it("re-announces no death for a session whose query lives", async () => {
    // A marker frame is pushed so the read ends on a real frame rather than
    // waiting out a stream that would correctly never produce a death.
    const h = harness();
    await started(h);
    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
    await iterator.next();
    h.engine.pushes.push(
      create(conversationv1.SessionUpdateSchema, {
        update: { case: "compacting", value: create(conversationv1.SessionCompactingSchema, {}) },
      }),
    );

    const seen: string[] = [];
    for (let index = 0; index < 16 && !seen.includes("update.compacting"); index++) {
      const frame = (await nextPush(iterator)).frame;
      seen.push(frame.case === "update" ? `update.${frame.value.update.case ?? "unset"}` : (frame.case ?? "unset"));
    }
    await iterator.return?.();

    expect(seen).toContain("update.compacting");
    expect(seen).not.toContain("update.queryDied");
  });

  it("states a counted vendor call before any frame pushed after it", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
    await nextPush(iterator);
    await nextPush(iterator);
    // Act: a vendor call, then a frame after it.
    await h.engine.onSdkMessage({
      type: "assistant",
      uuid: "00000000-0000-4000-8000-0000000000a1",
      timestamp: new Date(1_000_000).toISOString(),
      session_id: "s",
      parent_tool_use_id: null,
      message: { id: "msg_spend", role: "assistant", model: "claude-opus-5-5", content: [], usage: { input_tokens: 3, output_tokens: 5, cache_read_input_tokens: 100, cache_creation_input_tokens: 0 } },
    } as never);
    h.engine.pushes.push(
      create(conversationv1.SessionUpdateSchema, {
        update: { case: "compacting", value: create(conversationv1.SessionCompactingSchema, {}) },
      }),
    );
    // Every frame up to the one pushed after the call: the watch reads one
    // frame ahead, so a frame pushed before the call may still come first.
    const seen: shimv1.WatchSessionResponse["frame"][] = [];
    for (let index = 0; index < 16; index++) {
      const frame = (await nextPush(iterator)).frame;
      seen.push(frame);
      if (frame.case === "update" && frame.value.update.case === "compacting") break;
    }
    await iterator.return?.();
    // Assert: the spend is stated before the frame pushed after the call.
    const stated = seen.findIndex((f) => f.case === "measurements" && f.value.vendorSpend.length > 0);
    const after = seen.findIndex((f) => f.case === "update" && f.value.update.case === "compacting");
    expect(stated).toBeGreaterThanOrEqual(0);
    expect(stated).toBeLessThan(after);
    const spend = seen[stated]?.case === "measurements" ? seen[stated].value.vendorSpend : [];
    expect(spend.map((e) => [e.model, e.calls])).toEqual([["claude-opus-5-5", 1n]]);
  });

  it("counts a turn's calls and its subagent's under the cause its origin declares, the subagent by its type", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-merge" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.MERGE_TEST_REPAIR,
      }),
    );
    const usage = { input_tokens: 3, output_tokens: 5, cache_read_input_tokens: 100, cache_creation_input_tokens: 0 };
    // Act: the main loop spawns an Explore subagent, which makes a call of its own.
    await h.engine.onSdkMessage(
      answering(h, {
        type: "assistant",
        uuid: "00000000-0000-4000-8000-0000000000b1",
        timestamp: new Date(1_000_000).toISOString(),
        session_id: "s",
        parent_tool_use_id: null,
        message: {
          id: "msg_main",
          role: "assistant",
          model: "claude-opus-5-5",
          content: [{ type: "tool_use", id: "toolu_spawn", name: "Agent", input: { subagent_type: "Explore", prompt: "look" } }],
          usage,
        },
      } as never),
    );
    await h.engine.onSdkMessage(
      answering(h, {
        type: "assistant",
        uuid: "00000000-0000-4000-8000-0000000000b2",
        timestamp: new Date(1_000_000).toISOString(),
        session_id: "s",
        parent_tool_use_id: "toolu_spawn",
        message: { id: "msg_sub", role: "assistant", model: "claude-haiku-5-5", content: [], usage },
      } as never),
    );
    const spend = await statedSpend(h);
    // Assert
    expect(spend.map((e) => [e.agent, e.subagentType, e.cause, e.model])).toEqual([
      [conversationv1.VendorCallAgent.MAIN, "", conversationv1.VendorCallCause.MERGE, "claude-opus-5-5"],
      [conversationv1.VendorCallAgent.SUBAGENT, "Explore", conversationv1.VendorCallCause.MERGE, "claude-haiku-5-5"],
    ]);
  });

  it("re-announces on EVERY new watch, not only the first", async () => {
    const h = harness();
    await started(h);
    await frames(h, 2);

    expect((await frames(h, 2))[1]).toBe("sessionStarted");
  });

  it("re-states the ORIGINAL identity, which is fixed for the session", async () => {
    const h = harness();
    const opening = await started(h);
    const announced =
      opening.result.case === "success" ? opening.result.value.session?.vendorSessionId : undefined;

    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[
      Symbol.asyncIterator
    ]();
    await iterator.next();
    const second = await nextPush(iterator);
    await iterator.return?.();

    expect(
      second.frame.case === "sessionStarted"
        ? second.frame.value.vendorSessionId
        : undefined,
    ).toBe(announced);
  });

  it("re-states the resume handle IN FORCE after a rotation, not the start's", async () => {
    // A /clear rotates the conversation to a new id, and the start's id then
    // names a conversation nobody continues. A daemon adopting this shim
    // records what a later resume names, so it must hear the new one.
    const h = harness();
    const opening = await started(h);
    const original = opening.result.case === "success" ? opening.result.value.session?.vendorSessionId : undefined;
    await h.engine.onSdkMessage({
      type: "conversation_reset",
      new_conversation_id: "an-id-nothing-uses",
      uuid: "00000000-0000-4000-8000-000000000019",
      session_id: original,
    } as never);
    await h.engine.onSdkMessage(initMessage({ sessionId: "the-id-the-session-moved-to" }));
    // The rotation writes the link files, so it lands a tick later.
    await new Promise((resolve) => setImmediate(resolve));

    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
    await iterator.next();
    const second = await nextPush(iterator);
    await iterator.return?.();
    const start = second.frame.case === "sessionStarted" ? second.frame.value : undefined;

    expect(start?.vendorSessionId).toBe("the-id-the-session-moved-to");
  });

  it("re-states the turn in flight as it is NOW, not as the opening found it", async () => {
    // The opening's live membership is the one thing that is not a fact at
    // start: an adopting daemon needs what is live now.
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );

    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[
      Symbol.asyncIterator
    ]();
    await iterator.next();
    const second = await nextPush(iterator);
    await iterator.return?.();

    expect(
      second.frame.case === "sessionStarted"
        ? second.frame.value.turnInFlight?.value !== undefined
        : undefined,
    ).toBe(true);
  });
});

describe("GetLiveWork reconciliation", () => {
  /** One recorded shell run in the main agent's book, as the store holds it. */
  function recordedBashRun(unit: string): conversationv1.HistoryEntryAt {
    return create(conversationv1.HistoryEntryAtSchema, {
      at: create(conversationv1.HistoryPointerSchema, { value: "1" }),
      entry: create(conversationv1.HistoryEntrySchema, {
        entry: {
          case: "agentFrame",
          value: create(conversationv1.AgentFrameSchema, {
            result: {
              case: "update",
              value: create(conversationv1.AgentUpdateSchema, {
                update: {
                  case: "activity",
                  value: create(conversationv1.AgentActivitySchema, {
                    activityId: create(conversationv1.AgentActivityIdSchema, { value: unit }),
                    item: {
                      case: "bash",
                      value: create(conversationv1.AgentBashSchema, {
                        result: {
                          case: "start",
                          value: create(conversationv1.AgentBashStartSchema, {
                            command: create(conversationv1.AgentBashCommandSchema, {
                              line: "sleep 100",
                            }),
                            startedAt: create(conversationv1.AgentActivityStartedAtSchema, {
                              atMs: 5n,
                            }),
                          }),
                        },
                      }),
                    },
                  }),
                },
              }),
            },
          }),
        },
      }),
    });
  }

  /** One recorded unit of the main book, keyed `unit`, holding `item`. */
  function recordedUnit(unit: string, item: conversationv1.AgentActivity["item"]): conversationv1.HistoryEntryAt {
    return create(conversationv1.HistoryEntryAtSchema, {
      at: create(conversationv1.HistoryPointerSchema, { value: unit }),
      entry: create(conversationv1.HistoryEntrySchema, {
        entry: {
          case: "agentFrame",
          value: create(conversationv1.AgentFrameSchema, {
            result: {
              case: "update",
              value: create(conversationv1.AgentUpdateSchema, {
                update: {
                  case: "activity",
                  value: create(conversationv1.AgentActivitySchema, {
                    activityId: create(conversationv1.AgentActivityIdSchema, { value: unit }),
                    item,
                  }),
                },
              }),
            },
          }),
        },
      }),
    });
  }

  /** An announcement of `work` in the main book, stating `kind` and no unit row. */
  function recordedAnnouncement(work: string, kind: conversationv1.DetachedWorkKind["kind"]): conversationv1.HistoryEntryAt {
    return create(conversationv1.HistoryEntryAtSchema, {
      at: create(conversationv1.HistoryPointerSchema, { value: `announce-${work}` }),
      entry: create(conversationv1.HistoryEntrySchema, {
        entry: {
          case: "agentFrame",
          value: create(conversationv1.AgentFrameSchema, {
            result: {
              case: "detachedWork",
              value: create(conversationv1.AgentDetachedWorkSchema, {
                work: create(conversationv1.DetachedWorkIdSchema, { value: work }),
                kind: create(conversationv1.DetachedWorkKindSchema, { kind }),
              }),
            },
          }),
        },
      }),
    });
  }

  /** A session revived over a store holding `work` live and a book of `entries`. */
  function revivedOver(work: string, entries: conversationv1.HistoryEntryAt[]): Harness {
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession(work)],
    });
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries,
      boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
    });
    return h;
  }

  const RUNNING_SPAWN: conversationv1.AgentActivity["item"] = {
    case: "subagent",
    value: create(conversationv1.AgentSubagentSchema, {
      result: {
        case: "update",
        value: create(conversationv1.AgentSubagentUpdateSchema, {
          prompt: create(conversationv1.AgentSubagentPromptSchema, { text: "sweep" }),
        }),
      },
    }),
  };

  const ARMED_MONITOR: conversationv1.AgentActivity["item"] = {
    case: "monitor",
    value: create(conversationv1.AgentMonitorSchema, {
      result: { case: "start", value: create(conversationv1.AgentMonitorStartSchema, { description: "watch" }) },
    }),
  };

  it("leaves a recorded shell run live, writing no terminal: its spool is the sidecar's", async () => {
    // Arrange.
    const h = revivedOver("b01", [recordedBashRun("b01")]);

    // Act.
    await started(h);

    // Assert.
    expect(h.persistence.buffered.some((entry) => entry.upsertKey === "bash:b01:terminal")).toBe(false);
  });

  it("re-adopts the recorded shell run as live work at StartSession", async () => {
    // Arrange.
    const h = revivedOver("b01", [recordedBashRun("b01")]);

    // Act.
    const response = await started(h);

    // Assert.
    const live = response.result.case === "success" ? (response.result.value.session?.liveWork ?? []) : [];
    expect(live.map((work) => work.work?.value)).toEqual(["b01"]);
  });

  it("records the shell left for the sidecar at debug", async () => {
    // Arrange.
    const h = revivedOver("b01", [recordedBashRun("b01")]);
    const before = logSinkMark();

    // Act.
    await started(h);

    // Assert.
    const message = "a spool-backed run outlives the CLI process; it stays live and its terminal is the sidecar's";
    expect([logLevelFor(before, message), logContextFor(before, message)?.work_id]).toEqual(["debug", "b01"]);
  });

  /**
   * A session revived over a store holding `work` live and owned by the
   * SUBAGENT `sub-1`, whose own book holds `subEntries`; the main book is empty.
   */
  function revivedOverSubagentRun(work: string, subEntries: conversationv1.HistoryEntryAt[]): Harness {
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBy(work, "sub-1")],
    });
    h.persistence.pagesByAgent.set(
      "sub-1",
      create(conversationv1.HistoryPageSchema, {
        entries: subEntries,
        boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
      }),
    );
    return h;
  }

  const UNDESCRIBABLE = "live work of this session has no describable record, so its kind is unknown and it cannot be announced";

  it("re-adopts a subagent's live shell as a shell, owned by the subagent", async () => {
    // Arrange.
    const h = revivedOverSubagentRun("b01", [recordedBashRun("b01")]);

    // Act.
    const response = await started(h);

    // Assert.
    const live = response.result.case === "success" ? (response.result.value.session?.liveWork ?? []) : [];
    expect(live.map((work) => [work.work?.value, work.kind?.kind.case, work.owner?.value])).toEqual([["b01", "bash", "sub-1"]]);
  });

  it("records no undescribable-work error for a subagent's live shell", async () => {
    // Arrange.
    const h = revivedOverSubagentRun("b01", [recordedBashRun("b01")]);
    const before = logSinkMark();

    // Act.
    await started(h);

    // Assert.
    expect(logLevelFor(before, UNDESCRIBABLE)).toBeUndefined();
  });

  it("reads the subagent's own book to describe the subagent's run", async () => {
    // Arrange.
    const h = revivedOverSubagentRun("b01", [recordedBashRun("b01")]);

    // Act.
    await started(h);

    // Assert.
    expect(h.persistence.firstPageAgents).toContain("sub-1");
  });

  it("still reports a subagent's live shell whose start no book holds, naming its owner", async () => {
    // Arrange: the subagent's book states the run is a shell, but holds no start row for it.
    const h = revivedOverSubagentRun("b01", [
      recordedAnnouncement("b01", { case: "bash", value: create(conversationv1.DetachedWorkKindBashSchema, {}) }),
    ]);
    const before = logSinkMark();

    // Act.
    await started(h);

    // Assert.
    expect([logLevelFor(before, UNDESCRIBABLE), logContextFor(before, UNDESCRIBABLE)?.owner]).toEqual(["error", "sub-1"]);
  });

  it("closes a subagent's in-process run in the subagent's own book", async () => {
    // Arrange.
    const h = revivedOverSubagentRun("toolu_watch", [recordedUnit("toolu_watch", ARMED_MONITOR)]);

    // Act.
    await started(h);

    // Assert.
    const closing = [...h.persistence.buffered, ...h.persistence.durable].filter((entry) =>
      entry.upsertKey?.includes("toolu_watch"),
    );
    expect(closing.length > 0 && closing.every((entry) => entry.agentId?.value === "sub-1")).toBe(true);
  });

  /** The live work a new watch's re-announcement states. */
  async function reannouncedTo(h: Harness): Promise<conversationv1.AgentDetachedWork[] | undefined> {
    const watch = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
    await watch.next();
    const second = await nextPush(watch);
    await watch.return?.();
    return second.frame.case === "sessionStarted" ? second.frame.value.liveWork : undefined;
  }

  it("re-announces a subagent's live shell to a new watch as a shell, owned by the subagent", async () => {
    // Arrange.
    const h = revivedOverSubagentRun("b01", [recordedBashRun("b01")]);
    await started(h);

    // Act.
    const live = await reannouncedTo(h);

    // Assert.
    expect(live?.map((work) => [work.work?.value, work.kind?.kind.case, work.owner?.value])).toEqual([["b01", "bash", "sub-1"]]);
  });

  it("records no undescribable-work error when re-announcing a subagent's live shell", async () => {
    // Arrange.
    const h = revivedOverSubagentRun("b01", [recordedBashRun("b01")]);
    await started(h);
    const before = logSinkMark();

    // Act.
    await reannouncedTo(h);

    // Assert.
    expect(logLevelFor(before, UNDESCRIBABLE)).toBeUndefined();
  });

  it("never asks the vendor about survival at StartSession", async () => {
    // Arrange.
    const h = revivedOver("toolu_spawn", [recordedUnit("toolu_spawn", RUNNING_SPAWN)]);

    // Act.
    await started(h);

    // Assert.
    expect(h.queries[0]?.query.calls.filter((call) => call.startsWith("backgroundTasks"))).toEqual([]);
  });

  it("closes a recorded subagent run with its lost terminal: it ran inside the replaced CLI process", async () => {
    // Arrange.
    const h = revivedOver("toolu_spawn", [recordedUnit("toolu_spawn", RUNNING_SPAWN)]);

    // Act.
    await started(h);

    // Assert.
    expect(
      h.persistence.buffered
        .filter((entry) => entry.upsertKey === "activity:toolu_spawn")
        .map((entry) => entry.source.discriminator),
    ).toEqual(["activity.subagent.failure.lost.swept_up"]);
  });

  it("records the in-process closing at INFO, naming the reason", async () => {
    // Arrange.
    const h = revivedOver("toolu_spawn", [recordedUnit("toolu_spawn", RUNNING_SPAWN)]);
    const before = logSinkMark();

    // Act.
    await started(h);

    // Assert.
    const message = "closed live work that ran inside the CLI process: the CLI process that ran it was replaced";
    expect([logLevelFor(before, message), logContextFor(before, message)?.reason]).toEqual([
      "info",
      "the CLI process that ran it was replaced",
    ]);
  });

  it("does not re-adopt the closed subagent run", async () => {
    // Arrange.
    const h = revivedOver("toolu_spawn", [recordedUnit("toolu_spawn", RUNNING_SPAWN)]);

    // Act.
    const response = await started(h);

    // Assert.
    expect(response.result.case === "success" ? response.result.value.session?.liveWork : undefined).toEqual([]);
  });

  it("closes a recorded monitor with its ended arm: its watch was the CLI's", async () => {
    // Arrange.
    const h = revivedOver("toolu_mon", [recordedUnit("toolu_mon", ARMED_MONITOR)]);

    // Act.
    await started(h);

    // Assert.
    const closing = h.persistence.buffered.find((entry) => entry.upsertKey === "activity:toolu_mon");
    const frame = closing?.item.kind === "frame" ? closing.item.frame : undefined;
    const activity = frame?.result.case === "update" && frame.result.value.update.case === "activity" ? frame.result.value.update.value : undefined;
    expect(activity?.item.case === "monitor" ? activity.item.value.result.case : undefined).toBe("ended");
  });

  it("closes an item its announcement states is a subagent, with no unit row in the book", async () => {
    // Arrange.
    const h = revivedOver("toolu_sub", [
      recordedAnnouncement("toolu_sub", {
        case: "subagent",
        value: create(conversationv1.DetachedWorkKindSubagentSchema, { agentId: create(conversationv1.AgentIdSchema, { value: "toolu_sub" }) }),
      }),
    ]);

    // Act.
    await started(h);

    // Assert.
    expect(h.persistence.buffered.some((entry) => entry.upsertKey === "activity:toolu_sub")).toBe(true);
  });

  it("leaves live an item its announcement states is a shell, with no unit row in the book", async () => {
    // Arrange.
    const h = revivedOver("b09", [
      recordedAnnouncement("b09", { case: "bash", value: create(conversationv1.DetachedWorkKindBashSchema, {}) }),
    ]);

    // Act.
    await started(h);

    // Assert.
    expect(h.persistence.buffered.filter((entry) => entry.upsertKey.includes("b09"))).toEqual([]);
  });

  it("leaves live an item the record states no kind for, writing nothing for it", async () => {
    // Arrange.
    const h = revivedOver("b01", []);

    // Act.
    await started(h);

    // Assert.
    expect(h.persistence.buffered.filter((entry) => entry.upsertKey.includes("b01"))).toEqual([]);
  });

  it("records an item the record states no kind for at WARN, as the decision to leave it live", async () => {
    // Arrange.
    const h = revivedOver("b01", []);
    const before = logSinkMark();

    // Act.
    await started(h);

    // Assert.
    const message =
      "the record states no kind for this live work; it is left live, since only work that ran in the CLI process may be closed at revival";
    expect([logLevelFor(before, message), logContextFor(before, message)?.work_id]).toEqual(["warn", "b01"]);
  });

  it("re-announces the live membership as it is NOW on a new watch", async () => {
    // Landing 7: everything else on the opening is a fact at start, but a
    // daemon adopting a running shim needs the membership that is live now.
    const h = harness({ backgroundTasks: true });
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("b01")],
    });
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries: [recordedBashRun("b01")],
      boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
    });
    await started(h);
    await vendorRunsLive(h, "b01", "local_bash");

    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[
      Symbol.asyncIterator
    ]();
    await iterator.next();
    const second = await nextPush(iterator);
    await iterator.return?.();

    expect(
      second.frame.case === "sessionStarted"
        ? second.frame.value.liveWork.map(
            (work: conversationv1.AgentDetachedWork) => work.work?.value,
          )
        : undefined,
    ).toEqual(["b01"]);
  });

  it("REPORTS a book it could not read for a re-announcement as a session fault", async () => {
    // A watch that opens is better than one that fails, but a record plane the
    // shim cannot reach is a session-level fact, never a quiet empty list.
    const h = harness({ backgroundTasks: true });
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("b01")],
    });
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries: [recordedBashRun("b01")],
      boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
    });
    await started(h);
    await vendorRunsLive(h, "b01", "local_bash");
    h.persistence.openError = new PersistenceError(
      "store_unavailable",
      "the store is down",
    );

    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[
      Symbol.asyncIterator
    ]();
    await iterator.next();
    const unhealthy: boolean[] = [];
    // The re-announcement and the replayed current view sit ahead of the
    // restated diagnostics the fault produces; this drains past them and stops
    // as soon as one is seen, so it never waits on a frame that will not come.
    // The bound covers the re-announcement and every replayed arm
    // (SessionPushes.REPLAYED) with room to spare; stopping early costs nothing.
    for (let taken = 0; taken < 16 && !unhealthy.includes(true); taken++) {
      const next = await iterator.next();
      if (next.done === true) break;
      const frame = next.value.frame;
      if (frame.case !== "update") continue;
      const update = frame.value.update;
      if (update.case === "diagnostics") unhealthy.push(update.value.health.case === "unhealthy");
    }
    await iterator.return?.();

    // A fault restates the diagnostics, which is how every consumer learns it.
    expect(unhealthy).toContain(true);
  });

  it("writes a closing terminal for a subagent that did not survive", async () => {
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveAgents: [create(conversationv1.AgentIdSchema, { value: "sub-1" })],
    });

    await started(h);

    expect(
      h.persistence.buffered.some((entry) => entry.agentId?.value === "sub-1"),
    ).toBe(true);
  });

  it("settles an ask the record holds open as abandoned: the session that asked it is gone", async () => {
    // Arrange
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      openAsks: [
        create(conversationv1.SessionOpenAskSchema, {
          agent: create(conversationv1.AgentIdSchema, { value: "sub-1" }),
          ask: {
            case: "question",
            value: create(conversationv1.AgentQuestionSchema, {
              id: create(conversationv1.AgentQuestionIdSchema, { value: "toolu_orphan" }),
              result: { case: "start", value: create(conversationv1.AgentQuestionStartSchema, {}) },
            }),
          },
        }),
      ],
    });

    // Act
    await started(h);

    // Assert
    const settle = h.persistence.buffered.find((entry) => entry.upsertKey === "question:toolu_orphan");
    const update =
      settle?.item.kind === "frame" && settle.item.frame.result.case === "update"
        ? settle.item.frame.result.value.update
        : undefined;
    expect(
      update?.case === "question" && update.value.result.case === "success" ? update.value.result.value.outcome.case : undefined,
    ).toBe("abandoned");
  });

  it("does not close the main agent's own book", async () => {
    const h = harness();
    const response = await started(h);
    const agent =
      response.result.case === "success" ? (response.result.value.session?.vendorSessionId ?? "") : "";

    expect(h.persistence.buffered.some((entry) => entry.agentId?.value === agent && entry.item.kind === "frame")).toBe(
      false,
    );
  });

  it("scopes the StartSession live-work read to its own main agent", async () => {
    // The store is shared by every session on the host; an unscoped read
    // handed this session other sessions' running work to close.
    const h = harness();
    const response = await started(h);
    const agent =
      response.result.case === "success" ? (response.result.value.session?.vendorSessionId ?? "") : "";

    expect(h.persistence.liveWorkSessions).toEqual([agent]);
  });

  it("scopes a joining watch's re-announcement read to its own main agent", async () => {
    const h = harness({ backgroundTasks: true });
    const response = await started(h);
    const agent =
      response.result.case === "success" ? (response.result.value.session?.vendorSessionId ?? "") : "";

    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[
      Symbol.asyncIterator
    ]();
    await iterator.next();
    await nextPush(iterator);
    await iterator.return?.();

    expect(h.persistence.liveWorkSessions).toEqual([agent, agent]);
  });

  it("reports a refused re-announcement read as a session fault, never an empty membership", async () => {
    // `invalid_request` is this process's defect; reading it as "no book yet"
    // would re-announce nothing and say nothing.
    const h = harness({ backgroundTasks: true });
    await started(h);
    h.persistence.liveWorkError = new PersistenceError("invalid_request", "session: refused");

    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[
      Symbol.asyncIterator
    ]();
    await iterator.next();
    const unhealthy: boolean[] = [];
    // Bounded as the drain above is: the re-announcement and every replayed arm.
    for (let taken = 0; taken < 16 && !unhealthy.includes(true); taken++) {
      const next = await iterator.next();
      if (next.done === true) break;
      const frame = next.value.frame;
      if (frame.case !== "update") continue;
      const update = frame.value.update;
      if (update.case === "diagnostics") unhealthy.push(update.value.health.case === "unhealthy");
    }
    await iterator.return?.();

    expect(unhealthy).toContain(true);
  });

  it("reports a fault rather than failing the start when the store is unreachable", async () => {
    const h = harness();
    h.persistence.liveWorkError = new PersistenceError(
      "store_unavailable",
      "down",
    );

    expect((await started(h)).result.case).toBe("success");
  });
});

describe("the converter's own health", () => {
  /** The diagnostics the engine would state right now. */
  function diagnostics(h: Harness): conversationv1.SessionDiagnostics {
    const update = h.engine.pushes.diagnostics().update;
    if (update.case !== "diagnostics") throw new Error("the engine stated no diagnostics");
    return update.value;
  }

  const prose = (uuid: string): never =>
    ({
      type: "assistant",
      uuid,
      session_id: "s",
      parent_tool_use_id: null,
      message: { model: "claude-opus-5", content: [] },
    }) as never;

  it("reports a refused message as a converter_defect fault", async () => {
    const h = harness();
    await started(h);
    h.fold.faultFor = (message) => (message.type === "assistant" ? "the hook firing id is empty" : undefined);

    await h.engine.onSdkMessage(prose("u-defect"));

    const health = diagnostics(h).health;
    expect(health.case === "unhealthy" ? health.value.faults[0]?.kind.case : "").toBe("converterDefect");
  });

  it("names the converter as the faulting component", async () => {
    const h = harness();
    await started(h);
    h.fold.faultFor = (message) => (message.type === "assistant" ? "boom" : undefined);

    await h.engine.onSdkMessage(prose("u-defect"));

    const health = diagnostics(h).health;
    expect(health.case === "unhealthy" ? health.value.faults[0]?.component : "").toBe("converter");
  });

  it("opens a degraded window for the converter", async () => {
    const h = harness();
    await started(h);
    h.fold.faultFor = (message) => (message.type === "assistant" ? "boom" : undefined);

    await h.engine.onSdkMessage(prose("u-defect"));

    expect(diagnostics(h).degradedWindows[0]?.extent.case).toBe("open");
  });

  // THE TURN IS THE UNIT OF RECOVERY, not the message: the messages after a
  // refusal are the same turn's own remainder, and the turn that lost a record
  // stays degraded for its whole length. The `!fault-converter` /
  // `!fault-recover` pair states exactly that — the defective turn leaves an
  // OPEN window, and the clean turn after it is what closes it.
  it("stays degraded for the rest of the turn a message was refused in", async () => {
    const h = harness();
    await started(h);
    h.fold.faultFor = (message) =>
      (message as { uuid?: string }).uuid === "u-defect" ? "boom" : undefined;
    await h.engine.onSdkMessage(prose("u-defect"));

    await h.engine.onSdkMessage(prose("u-good"));

    expect(diagnostics(h).health.case).toBe("unhealthy");
  });

  it("returns to healthy at the end of a turn that refused nothing", async () => {
    const h = harness();
    await started(h);
    h.fold.faultFor = (message) =>
      (message as { uuid?: string }).uuid === "u-defect" ? "boom" : undefined;
    await h.engine.onSdkMessage(prose("u-defect"));
    await h.engine.onSdkMessage(resultMessage("u-result-1"));

    await h.engine.onSdkMessage(resultMessage("u-result-2"));

    expect(diagnostics(h).health.case).toBe("healthy");
  });

  it("closes the window with the number of messages it refused", async () => {
    const h = harness();
    await started(h);
    h.fold.faultFor = (message) =>
      (message as { uuid?: string }).uuid?.startsWith("u-defect") === true ? "boom" : undefined;
    await h.engine.onSdkMessage(prose("u-defect-1"));
    await h.engine.onSdkMessage(prose("u-defect-2"));
    await h.engine.onSdkMessage(resultMessage("u-result-1"));

    await h.engine.onSdkMessage(resultMessage("u-result-2"));

    const window = diagnostics(h).degradedWindows[0];
    expect(window?.extent.case === "closed" ? window.extent.value.droppedCount : -1n).toBe(2n);
  });

  it("opens ONE window across consecutive refusals", async () => {
    const h = harness();
    await started(h);
    h.fold.faultFor = () => "boom";

    await h.engine.onSdkMessage(prose("u-defect-1"));
    await h.engine.onSdkMessage(prose("u-defect-2"));

    expect(diagnostics(h).degradedWindows.length).toBe(1);
  });

  it("leaves the window OPEN at the end of the turn that refused a message", async () => {
    const h = harness();
    await started(h);
    h.fold.faultFor = (message) => (message.type === "assistant" ? "boom" : undefined);
    await h.engine.onSdkMessage(prose("u-defect"));

    await h.engine.onSdkMessage(resultMessage("u-result"));

    expect(diagnostics(h).degradedWindows[0]?.extent.case).toBe("open");
  });

  it("closes the window at the end of the next clean turn", async () => {
    const h = harness();
    await started(h);
    h.fold.faultFor = (message) => (message.type === "assistant" ? "boom" : undefined);
    await h.engine.onSdkMessage(prose("u-defect"));
    await h.engine.onSdkMessage(resultMessage("u-result-1"));
    h.fold.faultFor = () => undefined;

    await h.engine.onSdkMessage(resultMessage("u-result-2"));

    expect(diagnostics(h).degradedWindows[0]?.extent.case).toBe("closed");
  });
});

describe("the model the vendor answers on", () => {
  /** An assistant message reporting the model that produced it. */
  const answeredOn = (model: string, parentToolUseId: string | null = null): never =>
    ({
      type: "assistant",
      uuid: `u-${model}`,
      session_id: "s",
      parent_tool_use_id: parentToolUseId,
      message: { model, content: [] },
    }) as never;

  /** Every model name the engine pushed, in order. */
  async function pushedModels(h: Harness, act: () => Promise<void>): Promise<string[]> {
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    const names: string[] = [];
    const reading = (async () => {
      for (;;) {
        const step = await stream.next();
        if (step.done === true) return;
        const update = step.value.update;
        if (update.case === "modelChanged") names.push(update.value.effectiveModel?.name ?? "");
      }
    })();
    await act();
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));
    await reading;
    return names;
  }

  it("pushes model_changed for a model nothing asked for", async () => {
    const h = harness();
    await started(h);

    const names = await pushedModels(h, async () => {
      await h.engine.onSdkMessage(answeredOn("claude-haiku-4-5"));
    });

    expect(names).toContain("claude-haiku-4-5");
  });

  it("never adopts a subagent's model as the session's", async () => {
    const h = harness();
    await started(h);

    const names = await pushedModels(h, async () => {
      await h.engine.onSdkMessage(answeredOn("claude-haiku-4-5", "toolu_listener"));
    });

    expect(names).not.toContain("claude-haiku-4-5");
  });

  it("pushes nothing when the reported model is the one in effect", async () => {
    const h = harness();
    await started(h);

    const names = await pushedModels(h, async () => {
      await h.engine.onSdkMessage(answeredOn("claude-opus-5"));
    });

    expect(names.filter((name) => name === "claude-opus-5").length).toBe(1);
  });

  it("never adopts the synthetic marker as a model", async () => {
    const h = harness();
    await started(h);

    const names = await pushedModels(h, async () => {
      await h.engine.onSdkMessage(answeredOn(SYNTHETIC_MODEL));
    });

    expect(names).not.toContain(SYNTHETIC_MODEL);
  });

  /** The vendor's own announcement that it retried on another model. */
  const refusalFallback = (original: string, fallback: string): never =>
    ({
      type: "system",
      subtype: "model_refusal_fallback",
      uuid: `u-fallback-${fallback}`,
      session_id: "s",
      trigger: "refusal",
      direction: "retry",
      original_model: original,
      fallback_model: fallback,
      request_id: "req_fallback",
      api_refusal_category: "cyber",
      api_refusal_explanation: null,
      retracted_message_uuids: [],
      refused_user_message_uuid: null,
      content: `Switched to ${fallback}.`,
    }) as never;

  it("folds the vendor's refusal fallback into model_changed", async () => {
    const h = harness();
    await started(h);

    const names = await pushedModels(h, async () => {
      await h.engine.onSdkMessage(refusalFallback("claude-opus-5", "claude-haiku-4-5"));
    });

    expect(names).toContain("claude-haiku-4-5");
  });

  it("states nothing when the fallback names the model already in effect", async () => {
    const h = harness();
    await started(h);

    const names = await pushedModels(h, async () => {
      await h.engine.onSdkMessage(refusalFallback("claude-opus-5", "claude-opus-5"));
    });

    expect(names.filter((name) => name === "claude-opus-5").length).toBe(1);
  });

  it("states the fallback once when the fallback leg's answer agrees with it", async () => {
    const h = harness();
    await started(h);

    const names = await pushedModels(h, async () => {
      await h.engine.onSdkMessage(refusalFallback("claude-opus-5", "claude-haiku-4-5"));
      await h.engine.onSdkMessage(answeredOn("claude-haiku-4-5"));
    });

    expect(names.filter((name) => name === "claude-haiku-4-5").length).toBe(1);
  });

  it("never adopts the synthetic marker from a fallback record", async () => {
    const h = harness();
    await started(h);

    const names = await pushedModels(h, async () => {
      await h.engine.onSdkMessage(refusalFallback("claude-opus-5", SYNTHETIC_MODEL));
    });

    expect(names).not.toContain(SYNTHETIC_MODEL);
  });

  it("keeps the adopted model for the next message that agrees with it", async () => {
    const h = harness();
    await started(h);

    const names = await pushedModels(h, async () => {
      await h.engine.onSdkMessage(answeredOn("claude-haiku-4-5"));
      await h.engine.onSdkMessage(answeredOn("claude-haiku-4-5"));
    });

    expect(names.filter((name) => name === "claude-haiku-4-5").length).toBe(1);
  });
});

describe("fast mode", () => {
  /** A turn terminal restating the session's fast-mode state. */
  const resultWithFastMode = (state: string, reason?: string): never =>
    ({
      ...(resultMessage("u-fast") as unknown as Record<string, unknown>),
      fast_mode_state: state,
      ...(reason === undefined ? {} : { fast_mode_disabled_reason: reason }),
    }) as never;

  /** Every fast-mode arm the engine pushed, in order. */
  async function pushedFastMode(h: Harness, act: () => Promise<void>): Promise<string[]> {
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    const arms: string[] = [];
    const reading = (async () => {
      for (;;) {
        const step = await stream.next();
        if (step.done === true) return;
        const update = step.value.update;
        if (update.case === "fastMode") arms.push(update.value.state.case ?? "");
      }
    })();
    await act();
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));
    await reading;
    return arms;
  }

  it("pushes the state a result reports", async () => {
    const h = harness();
    await started(h);

    const arms = await pushedFastMode(h, async () => {
      await h.engine.onSdkMessage(resultWithFastMode("on"));
    });

    expect(arms).toContain("on");
  });

  it("carries the vendor's own reason on the off arm", async () => {
    const h = harness();
    await started(h);
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    const reasons: string[] = [];
    const reading = (async () => {
      for (;;) {
        const step = await stream.next();
        if (step.done === true) return;
        const update = step.value.update;
        if (update.case === "fastMode" && update.value.state.case === "off") {
          reasons.push(update.value.state.value.reason);
        }
      }
    })();

    await h.engine.onSdkMessage(resultWithFastMode("off", "preference"));
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));
    await reading;

    expect(reasons).toContain("preference");
  });

  it("distinguishes a cooldown from off", async () => {
    const h = harness();
    await started(h);

    const arms = await pushedFastMode(h, async () => {
      await h.engine.onSdkMessage(resultWithFastMode("cooldown"));
    });

    expect(arms).toContain("cooldown");
  });

  it("pushes an unchanged state only once", async () => {
    const h = harness();
    await started(h);

    const arms = await pushedFastMode(h, async () => {
      await h.engine.onSdkMessage(resultWithFastMode("on"));
      await h.engine.onSdkMessage(resultWithFastMode("on"));
    });

    expect(arms.filter((arm) => arm === "on").length).toBe(1);
  });

  it("pushes nothing for a result that states no fast-mode state", async () => {
    const h = harness();
    await started(h);

    const arms = await pushedFastMode(h, async () => {
      await h.engine.onSdkMessage(resultMessage("u-silent"));
    });

    expect(arms).toEqual([]);
  });

  it("replays the current state to a consumer that joins late", async () => {
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(resultWithFastMode("on"));

    const arms = await pushedFastMode(h, async () => undefined);

    expect(arms).toEqual(["on"]);
  });
});

describe("the session-started record", () => {
  it("states how long each awaited start step took", async () => {
    // Arrange.
    const h = harness();
    const mark = logSinkMark();

    // Act.
    await started(h);

    // Assert.
    const record = logRecordsSince(mark).find((entry) => entry.message === "session started");
    const context = record?.context ?? {};
    for (const step of ["mcp_status_ms", "live_work_ms"]) {
      expect(typeof context[step]).toBe("number");
    }
  });

  it("states the landing and standing the system prompt was composed for", async () => {
    // Arrange.
    const h = harness();
    const mark = logSinkMark();

    // Act.
    await started(h);

    // Assert.
    const record = logRecordsSince(mark).find((entry) => entry.message === "session started");
    expect(record?.context).toMatchObject({ profile: "agent", landing: "through_queue", standing: "linked_workspace" });
  });

  it("is not held back by a context reading the vendor has not answered", async () => {
    // Arrange: the vendor never answers getContextUsage.
    const h = harness({
      onQueryCreated: (query) => {
        query.getContextUsage = () => new Promise<ContextUsageLike>(() => undefined);
      },
    });

    // Act.
    const response = await started(h);

    // Assert.
    expect(response.result.case).toBe("success");
  });
});

describe("the keep-alive cadence's anchor: the conversation's last request, not the process", () => {
  const MINUTE = 60_000;
  /** The last real request's instant in these tests. */
  const TURN_AT = 1_800_000_000_000;

  /** Resume `resume-1`, whose last request is `line`, at `nowMs`. */
  async function resumedAt(nowMs: number, line: Record<string, unknown>): Promise<Harness> {
    const h = harness({ nowMs });
    writeTranscript(h.configDir, h.cwd, "resume-1", [line]);
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;
    return h;
  }

  it("schedules no beat on a restart after the cache expired", async () => {
    const h = await resumedAt(TURN_AT + 61 * MINUTE, cacheLine(TURN_AT, CACHE_TTL_1H_MS));

    expect(h.scheduler.pendingTimeout()).toBeUndefined();
  });

  it("schedules no beat for a 5-minute cache", async () => {
    const h = await resumedAt(TURN_AT + MINUTE, cacheLine(TURN_AT, CACHE_TTL_5M_MS));

    expect(h.scheduler.pendingTimeout()).toBeUndefined();
  });

  it("judges the transcript on the cold gate's clock", async () => {
    // `--fake`'s `coldGateLaterMs` resumes "an hour later" without waiting:
    // the cadence reads the same lapse the gate does.
    const h = harness({ nowMs: TURN_AT + 5 * MINUTE, coldGateLaterMs: 60 * MINUTE });
    writeTranscript(h.configDir, h.cwd, "resume-1", [cacheLine(TURN_AT, CACHE_TTL_1H_MS)]);
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    expect(h.scheduler.pendingTimeout()).toBeUndefined();
  });

});

/**
 * `engine`'s per-turn verbs are one-line delegations to `turns.*`
 * (`watchAgent: (request) => turns.watchAgent(request)`, and so on) — the
 * dispatch surface `service/server.ts` actually calls. `engine/turn.test.ts`
 * covers `turns.*` directly and exhaustively; nothing calls them THROUGH
 * `engine` in any unit test, which is why coverage saw these arrows as
 * zero-hit. This pins that the delegation itself works, with the cheapest
 * refusal each verb answers before a session exists.
 */
describe("the per-turn verbs, through the engine's own dispatch surface", () => {
  it("watchAgent refuses (at iteration) with no session started", async () => {
    const h = harness();

    await expect(
      (async () => {
        for await (const _ of h.engine.watchAgent(
          create(shimv1.WatchAgentRequestSchema, {}),
        )) {
          // refused before anything is yielded
        }
      })(),
    ).rejects.toThrow();
  });

  it("updateAgent refuses noSession with no session started", async () => {
    const h = harness();

    const response = await h.engine.updateAgent(create(shimv1.UpdateAgentRequestSchema, {}));

    expect(
      response.result.case === "failure" ? response.result.value.kind.case : undefined,
    ).toBe("noSession");
  });

  it("killTurn refuses noSession with no session started", async () => {
    const h = harness();

    const response = await h.engine.killTurn(create(shimv1.KillTurnRequestSchema, {}));

    expect(
      response.result.case === "failure" ? response.result.value.cause.case : undefined,
    ).toBe("noSession");
  });

  it("watchBash refuses (at iteration) with no work id named", async () => {
    const h = harness();

    await expect(
      (async () => {
        for await (const _ of h.engine.watchBash(create(shimv1.WatchBashRequestSchema, {}))) {
          // refused before anything is yielded
        }
      })(),
    ).rejects.toThrow();
  });

  it("stopBash refuses unknownWork for a work id nothing announced", async () => {
    const h = harness();

    const response = await h.engine.stopBash(
      create(shimv1.StopBashRequestSchema, {
        work: create(conversationv1.DetachedWorkIdSchema, { value: "b-nope" }),
      }),
    );

    expect(
      response.result.case === "failure" ? response.result.value.kind.case : undefined,
    ).toBe("unknownWork");
  });

  it("detachForeground refuses noSession with no session started", async () => {
    const h = harness();

    const response = await h.engine.detachForeground(
      create(shimv1.DetachForegroundRequestSchema, {
        unit: create(conversationv1.AgentActivityIdSchema, { value: "toolu_1" }),
      }),
    );

    expect(
      response.result.case === "failure" ? response.result.value.kind.case : undefined,
    ).toBe("noSession");
  });
});

/**
 * A standing grant's mode change: engine/turn.ts's `answer`/`answerOutcome`
 * (UpdateAgent's "answer" input arm, driven for both a question answer and a
 * permission decision) and engine/session.ts's `onPermissionModeSet` gate
 * callback (`permissionMode = mode; pushPermissionMode();`) were all zero-hit
 * -- nothing in this suite ever resolves a canUseTool ask THROUGH the engine's
 * own UpdateAgent RPC (permission-gate.test.ts exercises the gate directly, in
 * isolation, and its own onPermissionModeSet is a throwaway test callback).
 */
describe("a standing grant's mode change, delivered through UpdateAgent", () => {
  it("updates the session's own permission mode and pushes the change", async () => {
    const h = harness();
    await started(h);
    const spec = h.queries[0]?.spec;
    if (spec === undefined) throw new Error("no query");
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    const pushed: string[] = [];
    const reading = (async () => {
      for (;;) {
        const step = await stream.next();
        if (step.done === true) return;
        const update = step.value.update;
        if (update.case === "permissionModeChanged") {
          pushed.push(update.value.permissionMode?.mode.case ?? "");
        }
      }
    })();

    const pending = spec.canUseTool("Bash", {}, {
      signal: new AbortController().signal,
      toolUseID: "toolu_1",
      requestId: "req_1",
      suggestions: [{ type: "setMode", destination: "session", mode: "acceptEdits" }],
    } as never);
    await Promise.resolve();

    const response = await h.engine.updateAgent(
      create(shimv1.UpdateAgentRequestSchema, {
        input: create(conversationv1.AgentInputSchema, {
          input: {
            case: "answer",
            value: create(conversationv1.AgentAnswerSchema, {
              answer: {
                case: "permissionDecision",
                value: create(conversationv1.AgentPermissionDecisionSchema, {
                  ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
                  decision: {
                    case: "allowed",
                    value: create(conversationv1.AgentPermissionAllowedSchema, {
                      scope: {
                        case: "standing",
                        value: create(conversationv1.AgentPermissionAllowedStandingSchema, {
                          standing: toStanding([
                            { type: "setMode", destination: "session", mode: "acceptEdits" },
                          ]),
                        }),
                      },
                    }),
                  },
                }),
              },
            }),
          },
        }),
      }),
    );
    await pending;
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));
    await reading;

    expect(response.result.case).toBe("success");
    expect(pushed).toEqual(["default", "acceptEdits"]);
  });

  it("answerOutcome refuses noOpenAsk when the ask id names nothing open", async () => {
    const h = harness();
    await started(h);

    const response = await h.engine.updateAgent(
      create(shimv1.UpdateAgentRequestSchema, {
        input: create(conversationv1.AgentInputSchema, {
          input: {
            case: "answer",
            value: create(conversationv1.AgentAnswerSchema, {
              answer: {
                case: "permissionDecision",
                value: create(conversationv1.AgentPermissionDecisionSchema, {
                  ask: create(conversationv1.AgentPermissionIdSchema, { value: "nope" }),
                  decision: {
                    case: "denied",
                    value: create(conversationv1.AgentPermissionDeniedByUserSchema, { message: "no" }),
                  },
                }),
              },
            }),
          },
        }),
      }),
    );

    expect(
      response.result.case === "failure" ? response.result.value.kind.case : undefined,
    ).toBe("noOpenAsk");
  });
});

/** The MCP facts StartSession pushes (pushMcpServerStatus). */
describe("mcp server status, pushed at StartSession", () => {
  it("pushes one mcpServer update per declared server, each its own health arm", async () => {
    const h = harness({
      mcp: [
        { name: "docs", status: "connected" },
        { name: "search", status: "failed", error: "auth expired" },
      ] as McpServerStatusLike[],
    });
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    const seen: { name: string; health: string }[] = [];
    const reading = (async () => {
      for (;;) {
        const step = await stream.next();
        if (step.done === true) return;
        const update = step.value.update;
        if (update.case === "mcpServer") {
          seen.push({ name: update.value.name, health: update.value.health.case ?? "" });
        }
      }
    })();

    await started(h);
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));
    await reading;

    expect(seen).toEqual([
      { name: "docs", health: "connected" },
      { name: "search", health: "failed" },
    ]);
  });
});

describe("StopBash writes the interrupted terminal (concludeStoppedRuns)", () => {
  it("closes a live shell run the shim itself stopped", async () => {
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: "b01",
      tool_use_id: "toolu_1",
      task_type: "local_bash",
      description: "sleep 600",
      uuid: "00000000-0000-4000-8000-000000000000",
      session_id: h.queries[0]?.spec.binding.kind === "fresh" ? h.queries[0].spec.binding.sessionId : "",
    } as never);

    const response = await h.engine.stopBash(
      create(shimv1.StopBashRequestSchema, {
        work: create(conversationv1.DetachedWorkIdSchema, { value: "toolu_1" }),
      }),
    );

    expect(response.result.case).toBe("success");
    const wrote = h.persistence.buffered.some((entry) => {
      if (entry.item.kind !== "bash_run") return false;
      const result = entry.item.frame.result;
      if (result.case !== "success") return false;
      return result.value.outcome.case === "interrupted";
    });
    expect(wrote).toBe(true);
  });
});

/**
 * A gated call raised INSIDE a subagent (engine/session.ts's `agentFor`).
 *
 * `canUseTool`'s `agentID` is the agent TASK id, verbatim -- the same string
 * `task_started.task_id` states for the `local_agent` task (the capture corpus
 * settles it: testdata/captures/ctrl-b-detach-of-foreground-subagent). The
 * session ANNOUNCES the subagent under the spawning call's `tool_use_id`
 * instead, so before this every permission and question raised under a
 * subagent landed on the main agent's book with "the vendor raised an ask
 * under an agent this session never announced".
 */
describe("an ask raised under a subagent's vendor agent id", () => {
  /** Announce a live detached agent task spawned by `toolu_spawn`. */
  const spawnSubagent = async (h: Harness): Promise<void> => {
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: "a01",
      tool_use_id: "toolu_spawn",
      task_type: "agent",
      subagent_type: "general-purpose",
      description: "look something up",
      uuid: "00000000-0000-4000-8000-00000000000a",
      session_id: "s",
    } as never);
  };

  /** The book the gate's permission frame landed on. */
  const permissionBook = (h: Harness): string | undefined => {
    for (const entry of h.persistence.buffered) {
      if (entry.item.kind !== "frame") continue;
      const result = entry.item.frame.result;
      if (result.case !== "update") continue;
      if (result.value.update.case !== "permission") continue;
      return entry.agentId?.value;
    }
    return undefined;
  };

  it("books an ask named by the vendor task id under the live subagent", async () => {
    const h = harness();
    await started(h);
    await spawnSubagent(h);
    const spec = h.queries[0]?.spec;
    if (spec === undefined) throw new Error("no query");

    const pending = spec.canUseTool("Bash", {}, {
      signal: new AbortController().signal,
      toolUseID: "toolu_inner",
      agentID: "a01",
      requestId: "req_1",
    });
    await Promise.resolve();
    await h.engine.standDown("SIGTERM");
    await pending;

    expect(permissionBook(h)).toBe("toolu_spawn");
  });

  it("books an ask named by the spawning call under the live subagent", async () => {
    const h = harness();
    await started(h);
    await spawnSubagent(h);
    const spec = h.queries[0]?.spec;
    if (spec === undefined) throw new Error("no query");

    const pending = spec.canUseTool("Bash", {}, {
      signal: new AbortController().signal,
      toolUseID: "toolu_inner",
      agentID: "toolu_spawn",
      requestId: "req_1",
    });
    await Promise.resolve();
    await h.engine.standDown("SIGTERM");
    await pending;

    expect(permissionBook(h)).toBe("toolu_spawn");
  });

  it("falls back to the main agent once the subagent has concluded", async () => {
    const h = harness();
    await started(h);
    await spawnSubagent(h);
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_notification",
      task_id: "a01",
      status: "completed",
      output_file: "",
      summary: "",
      uuid: "00000000-0000-4000-8000-00000000000b",
      session_id: "s",
    } as never);
    const spec = h.queries[0]?.spec;
    if (spec === undefined) throw new Error("no query");

    const pending = spec.canUseTool("Bash", {}, {
      signal: new AbortController().signal,
      toolUseID: "toolu_inner",
      agentID: "a01",
      requestId: "req_1",
    });
    await Promise.resolve();
    await h.engine.standDown("SIGTERM");
    await pending;

    const sessionId =
      h.queries[0]?.spec.binding.kind === "fresh" ? h.queries[0].spec.binding.sessionId : "";
    expect(permissionBook(h)).toBe(mainAgentId(sessionId).value);
  });
});

/**
 * Settledness for an item with NO `result` oneof (engine/session.ts's
 * `noteForegroundUnits`).
 *
 * `AgentTaskAct` and its siblings carry an `act` rather than a lifecycle: the
 * act IS the whole unit. Deriving settledness from a `result` they do not have
 * left them in flight forever, and `DetachForeground` then answered
 * `not_detachable` for a unit that had plainly concluded.
 */
describe("a foreground unit whose item has no lifecycle", () => {
  it("is settled the moment its act is recorded", async () => {
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            {
              agentId: mainAgentId("vendor-session"),
              upsertKey: "k",
              source: { producer: "p", vendorUuid: "u", arm: "task_act" } as never,
              keepalive: false,
              turn: undefined,
              item: {
                kind: "frame",
                frame: create(conversationv1.AgentFrameSchema, {
                  result: {
                    case: "update",
                    value: create(conversationv1.AgentUpdateSchema, {
                      update: {
                        case: "activity",
                        value: create(conversationv1.AgentActivitySchema, {
                          activityId: create(conversationv1.AgentActivityIdSchema, {
                            value: "toolu_task",
                          }),
                          item: {
                            case: "taskAct",
                            value: create(conversationv1.AgentTaskActSchema, {
                              act: { case: "created", value: create(conversationv1.AgentTaskCreatedSchema, {}) },
                            }),
                          },
                        }),
                      },
                    }),
                  },
                }),
              },
            },
          ]
        : [];
    await h.engine.onSdkMessage({
      type: "assistant",
      uuid: "00000000-0000-4000-8000-00000000000c",
      session_id: "s",
      message: { id: "msg_1", role: "assistant", content: [] },
    } as never);

    const response = await h.engine.detachForeground(
      create(shimv1.DetachForegroundRequestSchema, {
        unit: create(conversationv1.AgentActivityIdSchema, { value: "toolu_task" }),
      }),
    );

    expect(
      response.result.case === "failure" ? response.result.value.kind.case : undefined,
    ).toBe("alreadyConcluded");
  });
});

/**
 * The IDE-diagnostics adjacency join (engine/session.ts's `lastChange`).
 *
 * The vendor's `diagnostics` attachment carries no tool id, so
 * convert/attachments.ts joins it to the change it concerns by the one
 * remembered write-or-edit unit -- and nothing assigned it, so every
 * diagnostics record fell to "IDE diagnostics arrived with no preceding write
 * or edit" and landed as residue.
 *
 * The remembered value carries the KIND as well as the id, because the report
 * lands on that unit's own arm and nothing else states which arm that is.
 */
describe("the last change the fold context carries", () => {
  /** Fold one activity of the given kind, then a later message that reads the context. */
  async function foldOneChange(
    kind: "write" | "edit",
    activityId: string,
  ): Promise<ReturnType<typeof harness>> {
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            {
              agentId: mainAgentId("vendor-session"),
              upsertKey: "k",
              source: { producer: "p", vendorUuid: "u", arm: kind } as never,
              keepalive: false,
              turn: undefined,
              item: {
                kind: "frame",
                frame: create(conversationv1.AgentFrameSchema, {
                  result: {
                    case: "update",
                    value: create(conversationv1.AgentUpdateSchema, {
                      update: {
                        case: "activity",
                        value: create(conversationv1.AgentActivitySchema, {
                          activityId: create(conversationv1.AgentActivityIdSchema, {
                            value: activityId,
                          }),
                          item:
                            kind === "edit"
                              ? { case: "edit", value: create(conversationv1.AgentEditSchema, {}) }
                              : { case: "write", value: create(conversationv1.AgentWriteSchema, {}) },
                        }),
                      },
                    }),
                  },
                }),
              },
            },
          ]
        : [];
    await h.engine.onSdkMessage({
      type: "assistant",
      uuid: "00000000-0000-4000-8000-00000000000d",
      session_id: "s",
      message: { id: "msg_1", role: "assistant", content: [] },
    } as never);

    // The attachment is a LATER message, which is the whole point of the join.
    await h.engine.onSdkMessage({
      type: "user",
      uuid: "00000000-0000-4000-8000-00000000000e",
      session_id: "s",
      message: { role: "user", content: [] },
    } as never);
    return h;
  }

  it("names the edit once one has been folded", async () => {
    const h = await foldOneChange("edit", "toolu_edit");

    expect(h.fold.contexts.at(-1)?.lastChange?.unit.value).toBe("toolu_edit");
  });

  it("states that an edit was an edit, so the report rides the edit arm", async () => {
    const h = await foldOneChange("edit", "toolu_edit");

    expect(h.fold.contexts.at(-1)?.lastChange?.kind).toBe("edit");
  });

  it("names the write once one has been folded", async () => {
    const h = await foldOneChange("write", "toolu_write");

    expect(h.fold.contexts.at(-1)?.lastChange?.unit.value).toBe("toolu_write");
  });

  it("states that a write was a write, so the report rides the write arm", async () => {
    const h = await foldOneChange("write", "toolu_write");

    expect(h.fold.contexts.at(-1)?.lastChange?.kind).toBe("write");
  });
});

describe("the vendor request the turn runs under", () => {
  /** An assistant message, with or without the vendor's request identity. */
  const assistant = (requestId?: string): never =>
    ({
      type: "assistant",
      uuid: "u-request-id",
      session_id: "s",
      parent_tool_use_id: null,
      message: { model: "claude-opus-5", content: [] },
      ...(requestId === undefined ? {} : { request_id: requestId }),
    }) as never;

  /** The request_id the logger stamps right now, undefined when it stamps none. */
  function stampedRequestId(): string | undefined {
    const [record] = logRecordsDuring(() => bindLog("shim.test.session", { operation: "shim.test.request-id" }).debug({}, "probe"));
    return record.request_id as string | undefined;
  }

  beforeEach(() => {
    // The logger is one process-wide singleton, so a previous turn's stamp is
    // dropped the way the end of that turn drops it.
    clearRequestId();
  });

  it("stamps the request the assistant message revealed", async () => {
    const h = harness();
    await started(h);

    await h.engine.onSdkMessage(assistant("req_revealed"));

    expect(stampedRequestId()).toBe("req_revealed");
  });

  it("stamps nothing when the assistant message names no request", async () => {
    const h = harness();
    await started(h);

    await h.engine.onSdkMessage(assistant());

    expect(stampedRequestId()).toBeUndefined();
  });

  it("drops the request id at the end of the turn that revealed it", async () => {
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(assistant("req_ends_with_the_turn"));

    await h.engine.onSdkMessage(resultMessage());

    expect(stampedRequestId()).toBeUndefined();
  });
});

/**
 * Every push the engine produced while `act` ran, narrowed by `pick`.
 *
 * The same shape the model and fast-mode suites above use: subscribe first, do
 * the thing, then stand the session down so the stream ends and the reader can
 * be awaited rather than raced.
 */
async function pushedUpdates<T>(
  h: Harness,
  pick: (update: conversationv1.SessionUpdate["update"]) => T | undefined,
  act: () => Promise<void>,
): Promise<T[]> {
  const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
  const seen: T[] = [];
  const reading = (async () => {
    for (;;) {
      const step = await stream.next();
      if (step.done === true) return;
      const got = pick(step.value.update);
      if (got !== undefined) seen.push(got);
    }
  })();
  await act();
  await h.engine.standDown("collected");
  await reading;
  return seen;
}

describe("a keep-alive's failed answer", () => {
  it("states a keep-alive whose turn ended in a failure on the session stream", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    h.fold.resultFor = () => ({
      case: "failure",
      value: create(conversationv1.AgentFailureSchema, {
        failure: {
          case: "apiRequestFailed",
          value: create(conversationv1.ApiRequestFailedSchema, { message: "Can't reach the API server (ENOTFOUND)" }),
        },
      }),
    });

    // Act.
    const failed = await pushedUpdates(
      h,
      (update) => (update.case === "keepaliveFailed" ? update.value.detail : undefined),
      () => keepaliveTurn(h, []),
    );

    // Assert.
    expect(failed).toEqual(["Can't reach the API server (ENOTFOUND)"]);
  });

  it("states nothing for a keep-alive whose turn succeeded", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    h.fold.resultFor = () => ({ case: "success", value: create(conversationv1.AgentSuccessSchema, {}) });

    // Act.
    const failed = await pushedUpdates(
      h,
      (update) => (update.case === "keepaliveFailed" ? update.value : undefined),
      () => keepaliveTurn(h, []),
    );

    // Assert.
    expect(failed).toEqual([]);
  });

  it("states nothing for a real turn that ended in a failure", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    h.fold.resultFor = () => ({
      case: "failure",
      value: create(conversationv1.AgentFailureSchema, {
        failure: {
          case: "apiRequestFailed",
          value: create(conversationv1.ApiRequestFailedSchema, {
            message: "overloaded",
            kind: { case: "overloaded", value: create(conversationv1.ApiOverloadedSchema, {}) },
          }),
        },
      }),
    });

    // Act.
    const failed = await pushedUpdates(
      h,
      (update) => (update.case === "keepaliveFailed" ? update.value : undefined),
      () => realTurn(h, "turn-1", []),
    );

    // Assert.
    expect(failed).toEqual([]);
  });
});

describe("ResolveVendorTask", () => {
  const request = (): shimv1.ResolveVendorTaskRequest =>
    create(shimv1.ResolveVendorTaskRequestSchema, {
      session: create(conversationv1.AgentIdSchema, { value: "agent-main" }),
      vendorTaskId: "a47cd5e35c91902a0",
    });
  const agent = create(conversationv1.AgentIdSchema, { value: "toolu_spawn" });

  it("answers the agent the store pairs with the task id", async () => {
    // Arrange.
    const h = harness();
    h.persistence.vendorTasks.set("a47cd5e35c91902a0", { kind: "found", agent, commission: undefined });

    // Act.
    const response = await h.engine.resolveVendorTask(request());

    // Assert.
    const success = response.result.case === "success" ? response.result.value : undefined;
    expect(success?.agent.case === "found" ? success.agent.value.agent?.value : "").toBe("toolu_spawn");
  });

  it("answers the name the agent's spawn gave it", async () => {
    // Arrange.
    const h = harness();
    h.persistence.vendorTasks.set("a47cd5e35c91902a0", {
      kind: "found",
      agent,
      commission: create(conversationv1.AgentSubagentPromptSchema, { text: "go", requestedName: "vetter" }),
    });

    // Act.
    const response = await h.engine.resolveVendorTask(request());

    // Assert.
    const success = response.result.case === "success" ? response.result.value : undefined;
    expect(success?.agent.case === "found" ? success.agent.value.requestedName : "").toBe("vetter");
  });

  it("leaves the name UNSET for an agent spawned unnamed", async () => {
    // Arrange.
    const h = harness();
    h.persistence.vendorTasks.set("a47cd5e35c91902a0", {
      kind: "found",
      agent,
      commission: create(conversationv1.AgentSubagentPromptSchema, { text: "go" }),
    });

    // Act.
    const response = await h.engine.resolveVendorTask(request());

    // Assert.
    const success = response.result.case === "success" ? response.result.value : undefined;
    expect(success?.agent.case === "found" ? success.agent.value.requestedName : "unexpected").toBeUndefined();
  });

  it("asks the store within the session the request names", async () => {
    // Arrange.
    const h = harness();

    // Act.
    await h.engine.resolveVendorTask(request());

    // Assert.
    expect(h.persistence.vendorTaskLookups).toEqual(["agent-main/a47cd5e35c91902a0"]);
  });

  it("answers not_recorded, a success, for a task id no agent is paired with", async () => {
    // Arrange.
    const h = harness();

    // Act.
    const response = await h.engine.resolveVendorTask(request());

    // Assert.
    expect(response.result.case === "success" ? response.result.value.agent.case : "").toBe("notRecorded");
  });

  it("answers store_unavailable when the store could not answer", async () => {
    // Arrange.
    const h = harness();
    h.persistence.vendorTasks.set("a47cd5e35c91902a0", { kind: "failed", detail: "database is locked" });

    // Act.
    const response = await h.engine.resolveVendorTask(request());

    // Assert.
    const failure = response.result.case === "failure" ? response.result.value : undefined;
    expect([failure?.kind.case, failure?.detail]).toEqual(["storeUnavailable", "database is locked"]);
  });

  it("records a store that could not answer at ERROR, naming the task id", async () => {
    // Arrange.
    const h = harness();
    h.persistence.vendorTasks.set("a47cd5e35c91902a0", { kind: "failed", detail: "database is locked" });
    const from = logSinkMark();

    // Act.
    await h.engine.resolveVendorTask(request());

    // Assert.
    const message = "the store could not say which agent a vendor task id names";
    expect({ level: logLevelFor(from, message), context: logContextFor(from, message) }).toMatchObject({
      level: "error",
      context: { task_id: "a47cd5e35c91902a0", detail: "database is locked" },
    });
  });
});

describe("ResolvePeerDelivery", () => {
  const request = (): shimv1.ResolvePeerDeliveryRequest =>
    create(shimv1.ResolvePeerDeliveryRequestSchema, {
      deliveryId: create(conversationv1.PeerDeliveryIdSchema, { value: "m-1" }),
    });
  const session = (value: string): conversationv1.AgentId => create(conversationv1.AgentIdSchema, { value });

  /** The session an answered end names, or "not recorded". */
  function endName(end: shimv1.ResolvePeerDeliveryEnd | undefined): string {
    return end?.end.case === "session" ? end.end.value.value : end?.end.case === "notRecorded" ? "not recorded" : "unset";
  }

  it("answers the sending session the store names", async () => {
    // Arrange.
    const h = harness();
    h.persistence.peerDeliveries.set("m-1", { kind: "read", sender: session("session-a"), recipient: session("session-b") });

    // Act.
    const response = await h.engine.resolvePeerDelivery(request());

    // Assert.
    expect(endName(response.result.case === "success" ? response.result.value.sender : undefined)).toBe("session-a");
  });

  it("answers the receiving session the store names", async () => {
    // Arrange.
    const h = harness();
    h.persistence.peerDeliveries.set("m-1", { kind: "read", sender: session("session-a"), recipient: session("session-b") });

    // Act.
    const response = await h.engine.resolvePeerDelivery(request());

    // Assert.
    expect(endName(response.result.case === "success" ? response.result.value.recipient : undefined)).toBe("session-b");
  });

  it("answers an end no recorded session holds as not recorded, a success", async () => {
    // Arrange.
    const h = harness();
    h.persistence.peerDeliveries.set("m-1", { kind: "read", sender: session("session-a"), recipient: undefined });

    // Act.
    const response = await h.engine.resolvePeerDelivery(request());

    // Assert.
    expect(endName(response.result.case === "success" ? response.result.value.recipient : undefined)).toBe("not recorded");
  });

  it("asks the store for the delivery id verbatim", async () => {
    // Arrange.
    const h = harness();

    // Act.
    await h.engine.resolvePeerDelivery(request());

    // Assert.
    expect(h.persistence.peerDeliveryLookups).toEqual(["m-1"]);
  });

  it("answers store_unavailable when the store could not answer", async () => {
    // Arrange.
    const h = harness();
    h.persistence.peerDeliveries.set("m-1", { kind: "failed", detail: "database is locked" });

    // Act.
    const response = await h.engine.resolvePeerDelivery(request());

    // Assert.
    const failure = response.result.case === "failure" ? response.result.value : undefined;
    expect([failure?.kind.case, failure?.detail]).toEqual(["storeUnavailable", "database is locked"]);
  });

  it("records a store that could not answer at ERROR, naming the delivery", async () => {
    // Arrange.
    const h = harness();
    h.persistence.peerDeliveries.set("m-1", { kind: "failed", detail: "database is locked" });
    const from = logSinkMark();

    // Act.
    await h.engine.resolvePeerDelivery(request());

    // Assert.
    const message = "the store could not say which sessions hold a peer delivery";
    expect({ level: logLevelFor(from, message), context: logContextFor(from, message) }).toMatchObject({
      level: "error",
      context: { delivery_id: "m-1", detail: "database is locked" },
    });
  });
});

describe("the vendor's own title for the conversation", () => {
  /** Every title the engine states while starting a resume over LINES. */
  async function titlesPushed(lines: unknown[]): Promise<string[]> {
    const h = harness({ nowMs: 1_000_100 });
    writeTranscript(h.configDir, h.cwd, "resume-1", lines);
    return pushedUpdates(
      h,
      (update) => (update.case === "title" ? update.value.text : undefined),
      async () => {
        const pending = h.engine.startSession(resumeRequest("resume-1"));
        (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
        await pending;
      },
    );
  }

  it("states the title the transcript already holds", async () => {
    const titles = await titlesPushed([
      assistantLine(),
      { type: "ai-title", aiTitle: "Add SPC j keybinding support", sessionId: "resume-1" },
    ]);

    expect(titles).toEqual(["Add SPC j keybinding support"]);
  });

  it("states nothing when the vendor has written no title", async () => {
    const titles = await titlesPushed([assistantLine()]);

    expect(titles).toEqual([]);
  });
});

describe("the context usage the vendor states, mapped field by field", () => {
  /** Every field of the vendor's answer populated, so each mapping is testable. */
  function fullUsage(overrides: Partial<ContextUsageLike> = {}): ContextUsageLike {
    return {
      categories: [
        { name: "messages", tokens: 10, color: "#111", isDeferred: true, kind: "deferred" },
        { name: "tools", tokens: 20, color: "#222", kind: "used" },
      ],
      totalTokens: 100,
      maxTokens: 200,
      rawMaxTokens: 300,
      percentage: 50,
      gridRows: [],
      model: "claude-opus-5",
      memoryFiles: [{ path: "/ws/CLAUDE.md", type: "project", tokens: 7 }],
      mcpTools: [{ name: "search", serverName: "docs", tokens: 9, isLoaded: true }],
      deferredBuiltinTools: [{ name: "WebFetch", tokens: 3, isLoaded: false }],
      systemTools: [{ name: "Bash", tokens: 4 }],
      systemPromptSections: [{ name: "identity", tokens: 5 }],
      agents: [{ agentType: "Explore", source: "builtin", tokens: 6 }],
      slashCommands: { totalCommands: 12, includedCommands: 8, tokens: 40 },
      skills: {
        totalSkills: 3,
        includedSkills: 2,
        tokens: 30,
        skillFrontmatter: [{ name: "graphify", source: "user", tokens: 11 }],
      },
      autoCompactThreshold: 190,
      isAutoCompactEnabled: true,
      messageBreakdown: {
        toolCallTokens: 1,
        toolResultTokens: 2,
        attachmentTokens: 3,
        assistantMessageTokens: 4,
        userMessageTokens: 5,
        redirectedContextTokens: 6,
        unattributedTokens: 7,
        toolCallsByType: [{ name: "Bash", callTokens: 8, resultTokens: 9 }],
        attachmentsByType: [{ name: "image", tokens: 10 }],
      },
      apiUsage: {
        input_tokens: 21,
        output_tokens: 22,
        cache_creation_input_tokens: 23,
        cache_read_input_tokens: 24,
      },
      ...overrides,
    };
  }

  /** Start a session whose vendor answers `getContextUsage` with `usage`. */
  async function usagePushedFor(usage: ContextUsageLike): Promise<conversationv1.SessionContextUsage> {
    const h = harness({ onQueryCreated: (query) => (query.contextUsage = usage) });
    const seen = await pushedUpdates(
      h,
      (update) => (update.case === "contextUsage" ? update.value : undefined),
      async () => {
        await started(h);
      },
    );
    const first = seen[0];
    if (first === undefined) throw new Error("the engine pushed no context usage");
    return first;
  }

  it("carries each category the vendor named", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.categories.map((category) => category.label)).toEqual(["messages", "tools"]);
  });

  it("states a category the vendor marked deferred", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.categories[0]?.isDeferred).toBe(true);
  });

  it("leaves a category the vendor said nothing about UNSTATED, not false", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.categories[1]?.isDeferred).toBeUndefined();
  });

  it("ROUNDS a fractional figure rather than losing the whole push", async () => {
    // `BigInt()` throws outright on a non-integer, which would turn one
    // fractional vendor field into a lost context-usage push and a fault.
    const usage = await usagePushedFor(fullUsage({ percentage: 84.6 }));

    expect(usage.percentage).toBe(85n);
  });

  it("carries the memory files the context holds", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.memoryFiles.map((file) => [file.path, file.tokens])).toEqual([["/ws/CLAUDE.md", 7n]]);
  });

  it("carries the mcp tools and whether each is loaded", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.mcpTools.map((tool) => [tool.name, tool.serverName, tool.isLoaded])).toEqual([
      ["search", "docs", true],
    ]);
  });

  it("carries the deferred builtin tools", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.deferredBuiltinTools.map((tool) => [tool.name, tool.isLoaded])).toEqual([
      ["WebFetch", false],
    ]);
  });

  it("carries the system tools", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.systemTools.map((tool) => [tool.name, tool.tokens])).toEqual([["Bash", 4n]]);
  });

  it("carries the system prompt sections", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.systemPromptSections.map((section) => section.name)).toEqual(["identity"]);
  });

  it("carries the agent definitions in context", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.agents.map((agent) => [agent.agentType, agent.source])).toEqual([
      ["Explore", "builtin"],
    ]);
  });

  it("states the slash-command block when the vendor declared one", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.slashCommands?.includedCommands).toBe(8n);
  });

  it("states the skills block, frontmatter included", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.skills?.skillFrontmatter.map((skill) => skill.name)).toEqual(["graphify"]);
  });

  it("states the auto-compact threshold the vendor declared", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.autoCompactThreshold).toBe(190n);
  });

  it("states the per-message breakdown the vendor declared", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.messageBreakdown?.unattributedTokens).toBe(7n);
  });

  it("carries the breakdown's per-tool call and result figures", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(
      usage.messageBreakdown?.toolCallsByType.map((entry) => [entry.name, entry.callTokens, entry.resultTokens]),
    ).toEqual([["Bash", 8n, 9n]]);
  });

  it("carries the breakdown's per-attachment-type figures", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.messageBreakdown?.attachmentsByType.map((entry) => entry.name)).toEqual(["image"]);
  });

  it("states the API usage the vendor reported for the last request", async () => {
    const usage = await usagePushedFor(fullUsage());

    expect(usage.apiUsage?.cacheReadInputTokens).toBe(24n);
  });

  it("states NO api usage when the vendor reported none", async () => {
    const usage = await usagePushedFor(fullUsage({ apiUsage: null }));

    expect(usage.apiUsage).toBeUndefined();
  });

  it("reports a getContextUsage failure as a vendor_query_failed fault", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.getContextUsage = () => Promise.reject(new Error("the vendor will not answer"));
      },
    });
    const faults = await pushedUpdates(
      h,
      (update) =>
        update.case === "diagnostics" ? update.value.health.case : undefined,
      async () => {
        await started(h);
      },
    );

    expect(faults).toContain("unhealthy");
  });
});

describe("the account's plan usage, read from the vendor", () => {
  const FIGURED: PlanUsageLike = {
    subscription_type: "max",
    rate_limits_available: true,
    rate_limits: { seven_day: { utilization: 8, resets_at: "2026-11-13T08:00:00Z" } },
  };

  /** Resolves once the session's query has made READS plan-usage reads. */
  function planUsageReads(h: Harness, reads: number): Promise<void> {
    const query = h.queries[0]?.query;
    if (query === undefined) throw new Error("the session made no query to read the plan usage on");
    return query.untilPlanUsageReads(reads);
  }

  /** Drive one prompt to its `result`, which is what re-reads the plan usage. */
  async function closeTurn(h: Harness): Promise<void> {
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    h.queries[0]?.query.emit(answering(h, resultMessage()));
    await new Promise((resolve) => setImmediate(resolve));
  }

  it("reads the plan usage at the session's start with the transcript scan skipped", async () => {
    // Arrange.
    const h = harness({ onQueryCreated: (query) => (query.planUsage = FIGURED) });

    // Act.
    await started(h);

    // Assert.
    await planUsageReads(h, 1);
    expect(h.queries[0]?.query.planUsageOptions).toEqual([{ skipBehaviors: true }]);
  });

  it("pushes the figures the start's read answered", async () => {
    // Arrange.
    const h = harness({ onQueryCreated: (query) => (query.planUsage = FIGURED) });

    // Act.
    const seen = await pushedUpdates(
      h,
      (update) => (update.case === "planUsage" ? update.value.sevenDay?.utilizationPercent : undefined),
      async () => {
        await started(h);
        await planUsageReads(h, 1);
      },
    );

    // Assert.
    expect(seen).toEqual([8]);
  });

  it("re-reads the plan usage at the turn's end", async () => {
    // Arrange.
    const h = harness({ onQueryCreated: (query) => (query.planUsage = FIGURED) });
    await started(h);
    await planUsageReads(h, 1);

    // Act.
    await closeTurn(h);

    // Assert.
    await planUsageReads(h, 2);
    expect(h.queries[0]?.query.planUsageOptions).toEqual([{ skipBehaviors: true }, { skipBehaviors: true }]);
  });

  it("pushes nothing for an account the plan limits do not apply to", async () => {
    // Arrange: the scripted vendor answers rate_limits_available false.
    const h = harness();

    // Act.
    const seen = await pushedUpdates(
      h,
      (update) => (update.case === "planUsage" ? update.value : undefined),
      async () => {
        await started(h);
        await planUsageReads(h, 1);
      },
    );

    // Assert.
    expect(seen).toEqual([]);
  });
});

describe("mcp server health, arm by arm", () => {
  /** The health arm the engine pushed for one declared server. */
  async function healthFor(status: McpServerStatusLike["status"]): Promise<string | undefined> {
    const h = harness({ mcp: [{ name: "docs", status }] as McpServerStatusLike[] });
    const seen = await pushedUpdates(
      h,
      (update) => (update.case === "mcpServer" ? (update.value.health.case ?? "") : undefined),
      async () => {
        await started(h);
      },
    );
    return seen[0];
  }

  it("states a server awaiting authorization as needs_auth", async () => {
    expect(await healthFor("needs-auth")).toBe("needsAuth");
  });

  it("states a server still connecting as pending", async () => {
    expect(await healthFor("pending")).toBe("pending");
  });

  it("states a server the user turned off as disabled", async () => {
    expect(await healthFor("disabled")).toBe("disabled");
  });

  it("reports an mcpServerStatus failure as a session fault", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.mcpServerStatus = () => Promise.reject(new Error("the vendor cannot probe its servers"));
      },
    });
    const before = h.engine.pushes.faultCount;
    await started(h);

    expect(h.engine.pushes.faultCount).toBeGreaterThan(before);
  });
});

describe("the model catalog's capabilities", () => {
  /** The catalog a session reports when the vendor declares `models`. */
  async function catalogFor(models: ModelInfoLike[]): Promise<conversationv1.ModelOption[]> {
    const h = harness({ onQueryCreated: (query) => (query.models = models) });
    const response = await started(h);
    return response.result.case === "success" ? (response.result.value.session?.modelCatalog ?? []) : [];
  }

  it("states the wire model an alias row resolves to", async () => {
    const catalog = await catalogFor([
      { value: "sonnet", displayName: "Sonnet", description: "alias", resolvedModel: "claude-sonnet-5" },
    ]);

    expect(catalog[0]?.capabilities?.resolvedModel?.name).toBe("claude-sonnet-5");
  });

  it("states effort UNSUPPORTED for a model that declares other capabilities but no effort", async () => {
    const catalog = await catalogFor([
      { value: "m", displayName: "M", description: "d", supportsAdaptiveThinking: true },
    ]);

    expect(catalog[0]?.capabilities?.effortSupport.case).toBe("effortUnsupported");
  });

  it("maps an effort level the shim does not know to UNSPECIFIED", async () => {
    const catalog = await catalogFor([
      {
        value: "m",
        displayName: "M",
        description: "d",
        supportsEffort: true,
        supportedEffortLevels: ["ludicrous"] as unknown as ModelInfoLike["supportedEffortLevels"],
      },
    ]);
    const support = catalog[0]?.capabilities?.effortSupport;

    expect(support?.case === "effortSupported" ? support.value.levels : undefined).toEqual([
      conversationv1.AgentEffortLevel.UNSPECIFIED,
    ]);
  });

  it("omits a catalog row whose value is the synthetic marker", async () => {
    const catalog = await catalogFor([
      { value: SYNTHETIC_MODEL, displayName: "Default", description: "the CLI's own pick" },
      { value: "opus", displayName: "Opus", description: "a real model" },
    ]);

    expect(catalog.map((option) => option.model?.name)).toEqual(["opus"]);
  });

  it("omits a catalog row whose value is empty", async () => {
    const catalog = await catalogFor([
      { value: "", displayName: "Default", description: "names no model" },
      { value: "opus", displayName: "Opus", description: "a real model" },
    ]);

    expect(catalog.map((option) => option.model?.name)).toEqual(["opus"]);
  });
});

/**
 * The fold's own rows, and what the engine does with them.
 *
 * A `PersistEntry` the fold produced, wrapped so each test states only the row
 * it cares about.
 */
function foldEntry(item: PersistEntry["item"], arm: string): PersistEntry {
  return {
    agentId: mainAgentId("vendor-session"),
    upsertKey: `k-${arm}`,
    source: { vendorUuid: `u-${arm}`, discriminator: arm },
    keepalive: false,
    turn: undefined,
    item,
  };
}

/** One assistant message, so a fold has something to answer. */
function assistantMessage(uuid: string): SdkMessage {
  return {
    type: "assistant",
    uuid,
    session_id: "s",
    parent_tool_use_id: null,
    message: { id: "msg_1", role: "assistant", content: [] },
  } as never;
}

/** The vendor's own compaction divider, which the anchor must not cross. */
function compactBoundaryMessage(uuid: string): SdkMessage {
  return {
    type: "system",
    subtype: "compact_boundary",
    uuid,
    session_id: "s",
    compact_metadata: { trigger: "auto", pre_tokens: 100 },
  } as never;
}

/** The vendor retiring the conversation, which the anchor must not cross. */
function conversationResetMessage(uuid: string): SdkMessage {
  return {
    type: "conversation_reset",
    uuid,
    session_id: "s",
    new_conversation_id: "00000000-0000-4000-8000-000000000abc",
  } as never;
}

/** Open a real turn, without waiting on anything it produces. */
/** Send `turnId` to join the running turn (`join_running_turn`), answering the StartTurn. */
function sendJoin(h: Harness, turnId: string): Promise<shimv1.StartTurnResponse> {
  return h.engine.startTurn(
    create(shimv1.StartTurnRequestSchema, {
      turn: create(conversationv1.TurnIdSchema, { value: turnId }),
      said: textSaid("also this"),
      origin: conversationv1.PromptOrigin.USER_SENT,
      joinRunningTurn: true,
    }),
  );
}

async function realPrompt(h: Harness, turnId: string): Promise<void> {
  await h.engine.startTurn(
    create(shimv1.StartTurnRequestSchema, {
      turn: create(conversationv1.TurnIdSchema, { value: turnId }),
      said: textSaid("go"),
      origin: conversationv1.PromptOrigin.USER_SENT,
    }),
  );
}

/** A whole real turn: the prompt, the records it produced, and its result. */
async function realTurn(
  h: Harness,
  turnId: string,
  records: SdkMessage[],
  resultUuid = `${turnId}-result-uuid`,
): Promise<void> {
  await realPrompt(h, turnId);
  for (const record of records) await h.engine.onSdkMessage(answering(h, record));
  await h.engine.onSdkMessage(answering(h, resultMessage(resultUuid)));
}

/** A whole keep-alive turn, beaten by the suite's own scheduler. */
async function keepaliveTurn(h: Harness, records: SdkMessage[]): Promise<void> {
  keepaliveNow(h);
  await new Promise((resolve) => setImmediate(resolve));
  for (const record of records) await h.engine.onSdkMessage(answering(h, record));
  await h.engine.onSdkMessage(answering(h, resultMessage("keepalive-result-uuid")));
}

/**
 * A reply frame as the vendor stamps it: naming the send it answers — the
 * LATEST send the engine minted a client uuid for, real or keep-alive
 * (sdk.d.ts, `user_message_uuid` / `user_message_uuids`). Every send is
 * stamped (ruled 2026-09-28), so every reply a test means as a send's answer
 * goes through here.
 */
/** The vendor spend the next watch states, read off its first measurements frame that states any. */
async function statedSpend(h: Harness): Promise<conversationv1.VendorSpend[]> {
  const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
  let spend: conversationv1.VendorSpend[] = [];
  for (let index = 0; index < 16 && spend.length === 0; index++) {
    const frame = (await nextPush(iterator)).frame;
    if (frame.case === "measurements") spend = frame.value.vendorSpend;
    if (index === 1) {
      h.engine.pushes.push(create(conversationv1.SessionUpdateSchema, { update: { case: "compacting", value: create(conversationv1.SessionCompactingSchema, {}) } }));
    }
  }
  await iterator.return?.();
  return spend;
}

function answering(h: Harness, message: SdkMessage): SdkMessage {
  const send = h.minted.at(-1);
  if (send === undefined) throw new Error("no send was minted a client uuid");
  return { ...message, user_message_uuid: send, user_message_uuids: [send] } as SdkMessage;
}

/** A real StartTurn, left pending: the caller decides when to await it. */
function startDuring(h: Harness, turnId: string, signal?: AbortSignal): Promise<shimv1.StartTurnResponse> {
  return h.engine.startTurn(
    create(shimv1.StartTurnRequestSchema, {
      turn: create(conversationv1.TurnIdSchema, { value: turnId }),
      said: textSaid("go"),
      origin: conversationv1.PromptOrigin.USER_SENT,
    }),
    signal,
  );
}

/**
 * Whether `promise` settles within a few event-loop turns — never a clock.
 *
 * Every step the engine takes before a StartTurn answers is a microtask or an
 * immediate (the scripted store and query answer in-process), so a start that
 * has not settled after these turns is waiting on something that has not
 * happened.
 */
async function settledSoon(promise: Promise<unknown>): Promise<boolean> {
  let done = false;
  void promise.then(
    () => {
      done = true;
    },
    () => {
      done = true;
    },
  );
  for (let turn = 0; turn < 20 && !done; turn++) await new Promise((resolve) => setImmediate(resolve));
  return done;
}

/** Each send the vendor received, as `keepalive` (it carries a client uuid) or `real`. */
function sendKinds(sends: readonly SdkUserMessage[]): string[] {
  // EVERY send carries a client uuid now (ruled 2026-09-28), so a keep-alive is
  // told by its marker, as the store and sidecar tell it.
  return sends.map((send) =>
    typeof send.message.content === "string" && send.message.content.startsWith(KEEPALIVE_PROMPT_MARKER)
      ? "keepalive"
      : "real",
  );
}

/** Let every queued send reach the drained prompt stream. */
async function drainTurns(): Promise<void> {
  for (let turn = 0; turn < 20; turn++) await new Promise((resolve) => setImmediate(resolve));
}

/** One activity frame row, as the fold produces them. */
function activityEntry(
  activityId: string,
  item: conversationv1.AgentActivity["item"],
  arm: string,
): PersistEntry {
  return foldEntry(
    {
      kind: "frame",
      frame: create(conversationv1.AgentFrameSchema, {
        result: {
          case: "update",
          value: create(conversationv1.AgentUpdateSchema, {
            update: {
              case: "activity",
              value: create(conversationv1.AgentActivitySchema, {
                activityId: create(conversationv1.AgentActivityIdSchema, { value: activityId }),
                item,
              }),
            },
          }),
        },
      }),
    },
    arm,
  );
}

describe("the session updates the fold itself produced", () => {
  it("fans out an arm the engine does not state itself", async () => {
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            foldEntry(
              {
                kind: "session_update",
                update: create(conversationv1.SessionUpdateSchema, {
                  update: {
                    case: "rateLimitStatus",
                    value: create(conversationv1.SessionRateLimitStatusSchema, {}),
                  },
                }),
              },
              "rate_limit_status",
            ),
          ]
        : [];

    const arms = await pushedUpdates(
      h,
      (update) => (update.case === "rateLimitStatus" ? "rateLimitStatus" : undefined),
      async () => {
        await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000a1"));
      },
    );

    expect(arms).toEqual(["rateLimitStatus"]);
  });

  it("DROPS a fold duplicate of an arm the engine owns", async () => {
    // One producer per arm, or a consumer sees the same flip twice.
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            foldEntry(
              {
                kind: "session_update",
                update: create(conversationv1.SessionUpdateSchema, {
                  update: {
                    case: "modelChanged",
                    value: create(conversationv1.SessionModelChangedSchema, {
                      effectiveModel: create(conversationv1.AgentModelSchema, {
                        name: "the-fold-said-this",
                      }),
                    }),
                  },
                }),
              },
              "model_changed",
            ),
          ]
        : [];

    const names = await pushedUpdates(
      h,
      (update) => (update.case === "modelChanged" ? update.value.effectiveModel?.name : undefined),
      async () => {
        await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000a2"));
      },
    );

    expect(names).not.toContain("the-fold-said-this");
  });
});

describe("the vendor's init when it names no real model", () => {
  it("keeps the model already in effect rather than adopting the synthetic marker", async () => {
    // `<synthetic>` is the CLI's stand-in for "no nameable model"; adopting it
    // would put an unspawnable id in the picker and every later field.
    const h = harness();
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);
    first.query.emit(
      initMessage({
        sessionId: first.spec.binding.kind === "fresh" ? first.spec.binding.sessionId : "",
        model: SYNTHETIC_MODEL,
      }),
    );
    const response = await pending;

    expect(
      response.result.case === "success" ? response.result.value.session?.effectiveModel?.name : undefined,
    ).toBe("claude-opus-5");
  });
});

/**
 * Every context cut the session wrote, in the order it wrote them, with the
 * entry that carried each. The one reading of a cut off the buffered writes,
 * so every test reads cuts the same way.
 */
function contextCutWrites(h: Harness): { entry: (typeof h.persistence.buffered)[number]; cut: conversationv1.ContextCut }[] {
  return h.persistence.buffered.flatMap((entry) => {
    if (entry.item.kind !== "frame") return [];
    const result = entry.item.frame.result;
    if (result.case !== "update") return [];
    const update = result.value.update;
    return update.case === "contextCut" ? [{ entry, cut: update.value }] : [];
  });
}

/** Every context cut the session wrote, in the order it wrote them. */
function contextCuts(h: Harness): conversationv1.ContextCut[] {
  return contextCutWrites(h).map(({ cut }) => cut);
}

describe("the vendor's own compaction, announced through system:status", () => {
  it("pushes `compacting` when the vendor says it started", async () => {
    const h = harness();
    await started(h);

    const arms = await pushedUpdates(
      h,
      (update) => (update.case === "compacting" ? "compacting" : undefined),
      async () => {
        await h.engine.onSdkMessage({
          type: "system",
          subtype: "status",
          status: "compacting",
          uuid: "00000000-0000-4000-8000-0000000000b1",
          session_id: "s",
        } as never);
      },
    );

    expect(arms).toEqual(["compacting"]);
  });

  it("names the pushed compaction by its first status, through the vendor's re-sends", async () => {
    const h = harness();
    await started(h);

    const ids = await pushedUpdates(
      h,
      (update) => (update.case === "compacting" ? (update.value.compaction?.value ?? "none") : undefined),
      async () => {
        for (const uuid of ["00000000-0000-4000-8000-0000000000c1", "00000000-0000-4000-8000-0000000000c2"]) {
          await h.engine.onSdkMessage({
            type: "system",
            subtype: "status",
            status: "compacting",
            uuid,
            session_id: "s",
          } as never);
        }
      },
    );

    expect(ids).toEqual(["00000000-0000-4000-8000-0000000000c1", "00000000-0000-4000-8000-0000000000c1"]);
  });

  it("puts the failed compaction's identity on its cut", async () => {
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "status",
      status: "compacting",
      uuid: "00000000-0000-4000-8000-0000000000d1",
      session_id: "s",
    } as never);

    await h.engine.onSdkMessage({
      type: "system",
      subtype: "status",
      compact_result: "failed",
      compact_error: "the model refused to summarize",
      uuid: "00000000-0000-4000-8000-0000000000d2",
      session_id: "s",
    } as never);

    const cut = contextCuts(h).at(-1);
    expect(cut?.cut.case === "compactionFailed" ? cut.cut.value.compaction?.value : undefined).toBe(
      "00000000-0000-4000-8000-0000000000d1",
    );
  });

  it("writes a compaction_failed page line carrying the vendor's own wording", async () => {
    // A failure has no `compact_boundary` record at all, so this is its ONLY
    // producer.
    const h = harness();
    await started(h);

    await h.engine.onSdkMessage({
      type: "system",
      subtype: "status",
      compact_result: "failed",
      compact_error: "the model refused to summarize",
      uuid: "00000000-0000-4000-8000-0000000000b2",
      session_id: "s",
    } as never);

    const cut = contextCuts(h).at(-1);
    expect(cut?.cut.case === "compactionFailed" ? cut.cut.value.error : undefined).toBe(
      "the model refused to summarize",
    );
  });

  it("states its own wording when the vendor named no error", async () => {
    const h = harness();
    await started(h);

    await h.engine.onSdkMessage({
      type: "system",
      subtype: "status",
      compact_result: "failed",
      uuid: "00000000-0000-4000-8000-0000000000b3",
      session_id: "s",
    } as never);

    const cut = contextCuts(h).at(-1);
    expect(cut?.cut.case === "compactionFailed" ? cut.cut.value.error : undefined).toBe(
      "the vendor's compaction failed",
    );
  });
});

describe("what the engine remembers from the fold's own frames", () => {
  it("RELAYS a denial the fold produced into the one memory of denied calls", async () => {
    // The policy and undecidable arms never reach the gate's ask, so the
    // `tool_result` that follows them must still be recognised as a relayed
    // deny rather than a call that ran.
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            foldEntry(
              {
                kind: "frame",
                frame: create(conversationv1.AgentFrameSchema, {
                  result: {
                    case: "update",
                    value: create(conversationv1.AgentUpdateSchema, {
                      update: {
                        case: "permission",
                        value: create(conversationv1.AgentPermissionSchema, {
                          gatedCall: create(conversationv1.AgentActivityIdSchema, {
                            value: "toolu_denied",
                          }),
                          result: {
                            case: "success",
                            value: create(conversationv1.AgentPermissionSuccessSchema, {
                              decision: {
                                case: "denied",
                                value: create(conversationv1.AgentPermissionDeniedSchema, {
                                  by: {
                                    case: "policy",
                                    value: create(
                                      conversationv1.AgentPermissionDeniedByPolicySchema,
                                      {},
                                    ),
                                  },
                                }),
                              },
                            }),
                          },
                        }),
                      },
                    }),
                  },
                }),
              },
              "permission_denied",
            ),
          ]
        : [];

    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000c1"));
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000c2"));

    expect(h.fold.contexts.at(-1)?.deniedCall("toolu_denied")).toBe(true);
  });

  it("ANNOUNCES the agent a spawn created, so a watch on it can be answered", async () => {
    // The daemon opens its WatchAgent the instant it sees the spawn — before a
    // single row of the child's exists.
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            activityEntry(
              "toolu_spawn",
              {
                case: "subagent",
                value: create(conversationv1.AgentSubagentSchema, {
                  result: {
                    case: "start",
                    value: create(conversationv1.AgentSubagentStartSchema, {
                      createdAgentId: create(conversationv1.AgentIdSchema, { value: "agent-child" }),
                    }),
                  },
                }),
              },
              "subagent_start",
            ),
          ]
        : [];
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000c3"));

    const iterator = h.engine
      .watchAgent(
        create(shimv1.WatchAgentRequestSchema, {
          target: create(conversationv1.AgentIdSchema, { value: "agent-child" }),
        }),
      )[Symbol.asyncIterator]();
    const first = await nextPush(iterator);
    await iterator.return?.();

    expect(first.frame.case).toBe("page");
  });

  it("REFUSES a watch on an agent this session never announced", async () => {
    const h = harness();
    await started(h);

    const iterator = h.engine
      .watchAgent(
        create(shimv1.WatchAgentRequestSchema, {
          target: create(conversationv1.AgentIdSchema, { value: "agent-nobody-minted" }),
        }),
      )[Symbol.asyncIterator]();

    await expect(iterator.next()).rejects.toThrow(/never been announced|no agent by that id/);
  });
});

describe("the live detached table, driven by the vendor's own messages", () => {
  /** `task_started` for one shell run. */
  const taskStarted = (overrides: Record<string, unknown> = {}): SdkMessage => taskStartedMessage(overrides);

  /** The command lines of every interrupted shell terminal this session wrote. */
  function interruptedCommands(h: Harness): string[] {
    return h.persistence.buffered.flatMap((entry) => {
      if (entry.item.kind !== "bash_run") return [];
      const result = entry.item.frame.result;
      if (result.case !== "success" || result.value.outcome.case !== "interrupted") return [];
      return [result.value.command?.line ?? ""];
    });
  }

  it("PATCHES a live item from the vendor's task_updated", async () => {
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(taskStarted());
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_updated",
      task_id: "t01",
      patch: { description: "sleep 900" },
      uuid: "00000000-0000-4000-8000-0000000000d1",
      session_id: "s",
    } as never);

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    expect(interruptedCommands(h)).toEqual(["sleep 900"]);
  });

  it("applies the vendor's LEVEL by replacement, retiring what it omits", async () => {
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(taskStarted());
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "background_tasks_changed",
      tasks: [],
      uuid: "00000000-0000-4000-8000-0000000000d2",
      session_id: "s",
    } as never);

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(response.result.case === "success" ? response.result.value.closed?.how.case : undefined).toBe(
      "idle",
    );
  });

  it("tells the fold which call a live task belongs to", async () => {
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(taskStarted());

    expect(h.fold.contexts.at(-1)?.liveTask("t01")).toEqual({ toolUseId: "toolu_run", taskType: "local_bash" });
  });

  it("tells the fold no kind for a live task whose start stated none", async () => {
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(taskStarted({ task_type: undefined }));

    expect(h.fold.contexts.at(-1)?.liveTask("t01")).toEqual({ toolUseId: "toolu_run" });
  });

  it("tells the fold nothing for a task id it never saw start", async () => {
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(taskStarted());

    expect(h.fold.contexts.at(-1)?.liveTask("t99")).toBeUndefined();
  });

  it("writes NO shell terminal for a stopped item that names no originating call", async () => {
    // Tracked for liveness, addressable by nobody: there is no unit to settle,
    // and inventing one would put work on a stream that never announced it.
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(taskStarted({ tool_use_id: undefined }));

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    expect(interruptedCommands(h)).toEqual([]);
  });

  it("writes NO shell terminal for a stopped SUBAGENT: its terminal is the spawn unit's", async () => {
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(taskStarted({ task_type: "local_agent" }));

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    expect(interruptedCommands(h)).toEqual([]);
  });
});

describe("a model name the vendor could not really state", () => {
  it("adopts nothing from a reported model that is only whitespace", async () => {
    const h = harness();
    await started(h);
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    const names: string[] = [];
    const reading = (async () => {
      for (;;) {
        const step = await stream.next();
        if (step.done === true) return;
        const update = step.value.update;
        if (update.case === "modelChanged") names.push(update.value.effectiveModel?.name ?? "");
      }
    })();

    await h.engine.onSdkMessage({
      type: "assistant",
      uuid: "00000000-0000-4000-8000-0000000000e1",
      session_id: "s",
      parent_tool_use_id: null,
      message: { model: "   ", content: [] },
    } as never);
    await h.engine.standDown("done");
    await reading;

    expect(names.filter((name) => name.trim() === "")).toEqual([]);
  });
});

describe("folding before the session has an identity", () => {
  it("REFUSES to fold a vendor message, rather than keying rows to nothing", async () => {
    const h = harness();

    await expect(
      h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000e2")),
    ).rejects.toThrow(/identity is not established/);
  });
});

describe("the vendor query dying under the loop", () => {
  it("reports an iterator failure as query_died.iterator_failure", async () => {
    const h = harness();
    await started(h);
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    const causes: string[] = [];
    const reading = (async () => {
      for (;;) {
        const step = await stream.next();
        if (step.done === true) return;
        const update = step.value.update;
        if (update.case === "queryDied") causes.push(update.value.cause.case ?? "");
      }
    })();

    // The loop is PARKED in the iterator; a stream that merely ends under a
    // parked reader is an EOF. A message first unparks it, so the failure is
    // raised on the next pull, which is how a real iterator throws.
    h.queries[0]?.query.emit(assistantMessage("00000000-0000-4000-8000-0000000000e3"));
    h.queries[0]?.query.fail(new Error("the vendor stream broke"));
    for (let attempt = 0; attempt < 50 && causes.length === 0; attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
    await h.engine.standDown("done");
    await reading;

    expect(causes).toContain("iteratorFailure");
  });
});

describe("a vendor that ENDS the opening instead of announcing it", () => {
  /**
   * WHAT THIS GUARDS: that `INIT_TIMEOUT_MS` is a bound on SILENCE and nothing
   * else. The grounded failure (2026-09-13, workspace 2b81f45a724642ef) had the
   * vendor emit a `SessionStart:resume` hook and then stop, and every one of
   * these arms used to sit out the full 45s before answering — long enough for
   * the daemon's own bound to fire first and blame the shim.
   *
   * EVERY HARNESS HERE HOLDS THE PROVEN-LIVE SIGNAL. A start now settles on one
   * answered control round-trip, and a scripted query answers it in a
   * microtask — so without the hold the start would succeed before any of these
   * subjects (a stream that ends, an error result, a blocking hook, the
   * silence bound) could land, and every one of these tests would be asserting
   * a race rather than the arm it names.
   *
   * Every bound here is generous ON PURPOSE: a test that passed because the
   * bound fired would prove the opposite of what it claims.
   */
  const AMPLE = 60_000;

  it("settles the start when the vendor's stream ENDS before its init", async () => {
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());

    (await untilQuery(h, 0)).query.end();

    expect(failureCause(await pending)).toBe("vendorStartFailed");
  });

  it("names the query's end as the reason when the stream ends before the init", async () => {
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());

    (await untilQuery(h, 0)).query.end();

    const response = await pending;
    expect(response.result.case === "failure" ? response.result.value.detail : "").toContain(
      "the vendor query ended before its init message",
    );
  });

  it("settles the start when the vendor's stream THROWS before its init", async () => {
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);

    // The loop is PARKED in the iterator, and a stream that merely ends under a
    // parked reader is an EOF. One message unparks it, so the failure is raised
    // on the next pull — which is how a real iterator throws.
    first.query.emit(hookResponse({ outcome: "success", output: "" }));
    first.query.fail(new Error("spawn ENOENT"));

    const response = await pending;
    expect(response.result.case === "failure" ? response.result.value.detail : "").toContain(
      "spawn ENOENT",
    );
  });

  it("settles the start when the vendor answers the opening with an error result", async () => {
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());

    (await untilQuery(h, 0)).query.emit(errorResultMessage());

    expect(failureCause(await pending)).toBe("vendorStartFailed");
  });

  it("relays the vendor's own text when an error result refuses the opening", async () => {
    // THE VENDOR'S WORDS, NOT THE SHIM'S. "No conversation found with session
    // ID ..." is an answer a reader can act on; "did not send its init message"
    // is not.
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());

    (await untilQuery(h, 0)).query.emit(
      errorResultMessage({ errors: ["No conversation found with session ID: bf5fcae1"] }),
    );

    const response = await pending;
    expect(response.result.case === "failure" ? response.result.value.detail : "").toContain(
      "No conversation found with session ID: bf5fcae1",
    );
  });

  it("leaves a SUCCESSFUL result before the init to the turn engine", async () => {
    // Only an ERROR result ends an opening. A success-shaped result is an
    // ordinary terminal and must not refuse a session that then opens fine.
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);
    first.query.emit(resultMessage());
    first.query.emit(initMessage({ sessionId: freshSessionId(first.spec) }));
    // The opening still wants its catalog, which the hold was keeping back so
    // the result could land first.
    first.query.releaseModels();

    expect((await pending).result.case).toBe("success");
  });

  it("carries the vendor child's stderr into a start that timed out on silence", async () => {
    // THE BOUND STILL FIRES FOR TRUE SILENCE, and when the child explained
    // itself on stderr the refusal says so rather than reporting the quiet.
    // THE BOUND IS FIRED BY THE TEST, after the stderr line: on a real clock a
    // loaded host let the 5ms bound fire before the line was delivered, and
    // the refusal rightly reported only the quiet.
    vi.useFakeTimers({ toFake: ["setTimeout", "clearTimeout"] });
    onTestFinished(() => {
      vi.useRealTimers();
    });
    const h = harness({ initTimeoutMs: 5, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());
    (await untilQuery(h, 0)).spec.onStderr?.("Error: the resume handle is not recognized");
    vi.advanceTimersByTime(5);

    const response = await pending;
    expect(response.result.case === "failure" ? response.result.value.detail : "").toContain(
      "the vendor said: Error: the resume handle is not recognized",
    );
  });

  it("closes the vendor query a failed start had opened", async () => {
    // NO ORPHANED CHILD. The retry must be the only writer on the
    // conversation; the failed attempt's query is not left running beside it.
    const h = harness({ initTimeoutMs: 5, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });

    await h.engine.startSession(freshRequest());

    expect(h.queries[0]?.query.calls).toContain("close");
  });

  it("raises no query_died fault for the query a failed start closed", async () => {
    // A RELEASED QUERY'S END IS NOT THE SESSION'S DEATH. Reporting one left a
    // shim that had merely refused a start carrying a permanent vendor fault.
    const h = harness({ initTimeoutMs: 5, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pushed: string[] = [];
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    const reading = (async () => {
      for (;;) {
        const step = await stream.next();
        if (step.done === true) return;
        pushed.push(step.value.update.case ?? "");
      }
    })();

    await h.engine.startSession(freshRequest());
    for (let attempt = 0; attempt < 20; attempt++) await new Promise((r) => setImmediate(r));
    await h.engine.standDown("done");
    await reading;

    expect(pushed).not.toContain("queryDied");
  });

  it("records what the vendor DID emit before the start failed", async () => {
    // THE NEXT OCCURRENCE EXPLAINS ITSELF. The grounded failure's only evidence
    // was a store frame decoded by hand, because nothing logged the kinds.
    // THE BOUND IS FIRED BY THE TEST, after the frame is delivered: on a real
    // clock a loaded host let the 5ms bound fire before the frame was read,
    // and the record rightly named no kind.
    vi.useFakeTimers({ toFake: ["setTimeout", "clearTimeout"] });
    onTestFinished(() => {
      vi.useRealTimers();
    });
    const h = harness({ initTimeoutMs: 5, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const before = logSinkMark();
    const pending = h.engine.startSession(freshRequest());
    (await untilQuery(h, 0)).query.emit(hookResponse({ outcome: "success", output: "" }));
    // Every microtask the frame's delivery queued runs before this macrotask.
    await new Promise((resolve) => setImmediate(resolve));
    vi.advanceTimersByTime(5);
    await pending;

    expect(logContextFor(before, "what the vendor emitted before the start failed")?.["pre_init_kinds"]).toBe(
      "system:hook_response",
    );
  });

  it("records the account root the failed start was spawned under", async () => {
    // A SILENT START IS DIAGNOSED FROM THE SHIM'S SIDE OR NOT AT ALL. Which
    // account root and which trust key govern this directory is half of that,
    // and it was on neither side's record.
    const h = harness({ initTimeoutMs: 5, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const before = logSinkMark();

    await h.engine.startSession(freshRequest());

    expect(logContextFor(before, "what the vendor emitted before the start failed")?.["trust_root"]).toBe(
      "/ws",
    );
  });

  it("names the control round-trip the start settles on when only hook events arrived", async () => {
    // THE GROUNDED SILENCE HAS A CAUSE, AND THE REFUSAL SHOULD SAY IT. The
    // start settles on one control round-trip, so "hook events then nothing,
    // and no control answer either" is the shape of a child that is not
    // serving at all rather than of a slow one.
    const h = harness({ initTimeoutMs: 5, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());
    (await untilQuery(h, 0)).query.emit(hookResponse({ outcome: "success", output: "" }));

    const response = await pending;
    expect(response.result.case === "failure" ? response.result.value.detail : "").toContain(
      "The start settles on one control round-trip, so a child this quiet is not serving its control channel at all",
    );
  });

  it("names the trust entry to confirm, and the file it lives in", async () => {
    // THE COMPANION FAULT. An untrusted workspace does not hang, but it runs
    // with its permission allowlists dropped and says so only on a stderr line
    // nobody reads, so the one refusal a reader does see names the key.
    const h = harness({ initTimeoutMs: 5, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());
    (await untilQuery(h, 0)).query.emit(hookResponse({ outcome: "success", output: "" }));

    const response = await pending;
    expect(response.result.case === "failure" ? response.result.value.detail : "").toContain(
      'projects["/ws"].hasTrustDialogAccepted is true in',
    );
  });

  it("keeps the bare bound when the vendor emitted something other than hooks", async () => {
    // A VENDOR THAT WAS TALKING HAS A MORE SPECIFIC STORY. The init-on-first-
    // turn reading would talk over it, so it is claimed only for the shape it
    // was grounded on.
    const h = harness({ initTimeoutMs: 5, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());
    (await untilQuery(h, 0)).query.emit(assistantMessage("uuid-pre-init"));

    const response = await pending;
    expect(response.result.case === "failure" ? response.result.value.detail : "").toBe(
      "the vendor neither answered a control request nor said anything within 5ms",
    );
  });
});

/**
 * THE PROVEN-LIVE SIGNAL A START SETTLES ON.
 *
 * WHAT THIS GUARDS: that `StartSession` never again waits for a message the
 * vendor does not send until it is prompted. Grounded 2026-09-13 against
 * claude 2.1.220 AND 2.1.270, driven exactly as this shim drives them: the
 * child answers control requests in ~300ms and emits no `system:init` at all
 * until a first user message arrives. A start that waited for `init` before it
 * would accept a prompt therefore deadlocked on every real session.
 */
describe("the proven-live signal a start settles on", () => {
  it("settles the start on the control round-trip, with no init at all", async () => {
    const h = harness();

    const response = await h.engine.startSession(freshRequest());

    expect(response.result.case).toBe("success");
  });

  it("proves the child live by ASKING it something, not by waiting", async () => {
    // The round-trip is the whole proof, and it has to have actually happened:
    // a start that answered success without asking would be asserting nothing.
    const h = harness();

    await h.engine.startSession(freshRequest());

    expect(h.queries[0]?.query.calls).toContain("supportedModels");
  });

  it("spends ONE control call on the catalog, not two", async () => {
    // The round-trip's answer IS `SessionStarted.model_catalog`, so the opening
    // reads it once. A second read here would spend a vendor call to learn what
    // the start already knows.
    const h = harness();

    await h.engine.startSession(freshRequest());

    expect(h.queries[0]?.query.calls.filter((call) => call === "supportedModels")).toHaveLength(1);
  });

  it("carries the catalog the round-trip answered into the opening", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.models = [{ value: "claude-opus-5", displayName: "O", description: "d" }];
      },
    });

    const response = await h.engine.startSession(freshRequest());

    expect(
      response.result.case === "success"
        ? response.result.value.session?.modelCatalog.map((option) => option.model?.name)
        : undefined,
    ).toEqual(["claude-opus-5"]);
  });

  it("states the agent binary version from the SDK's manifest, with no init", async () => {
    // `SessionRuntime.agent_binary_version` is non-optional and init is what
    // used to state it. The SDK's own bundled manifest states it too, which is
    // why an opening that never sees an init is still a legal message.
    const h = harness();

    const response = await h.engine.startSession(freshRequest());

    expect(
      response.result.case === "success"
        ? response.result.value.session?.runtime?.agentBinaryVersion
        : undefined,
    ).toBe("2.1.999");
  });

  it("still settles on `init` when a vendor announces one FIRST", async () => {
    // THE OLDER VENDOR'S SHAPE, unchanged. The live signal is held so init is
    // provably what settles this start rather than racing it.
    const h = harness({ holdLiveSignal: true, liveSignalTimeoutMs: 60_000 });
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);
    first.query.emit(initMessage({ sessionId: freshSessionId(first.spec) }));
    first.query.releaseModels();

    expect((await pending).result.case).toBe("success");
  });

  it("applies the permission mode the first turn's init reports", async () => {
    // AN INIT FACT LEARNED LATE IS STILL LEARNED. The start asked for `default`
    // and the vendor answered on `plan`, which nothing else would ever say.
    const h = harness();
    await h.engine.startSession(freshRequest());

    const seen = await pushedUpdates(
      h,
      (update) =>
        update.case === "permissionModeChanged"
          ? update.value.permissionMode?.mode.case
          : undefined,
      async () => {
        h.queries[0]?.query.emit({
          ...initMessage({ sessionId: freshSessionId(h.queries[0].spec) }),
          permissionMode: "plan",
        } as SdkMessage);
        await untilPushed(h.engine.pushes, "expect(h.fold.seen.length).toBeGreaterThan(0);", () =>
          holds(() => {
            expect(h.fold.seen.length).toBeGreaterThan(0);
          }),
        );
      },
    );

    expect(seen).toContain("plan");
  });

  it("says nothing when the first turn's init merely RESTATES the start's facts", async () => {
    // The ordinary case: init agrees with what the opening already announced,
    // and a push for a fact that did not change is noise on every surface. The
    // one entry here is the fan-out REPLAYING the mode to a joining consumer,
    // which is the start's own push and not a second statement of it.
    const h = harness();
    await h.engine.startSession(freshRequest());

    const seen = await pushedUpdates(
      h,
      (update) =>
        update.case === "permissionModeChanged"
          ? update.value.permissionMode?.mode.case
          : undefined,
      async () => {
        h.queries[0]?.query.emit(initMessage({ sessionId: freshSessionId(h.queries[0].spec) }));
        await untilPushed(h.engine.pushes, "expect(h.fold.seen.length).toBeGreaterThan(0);", () =>
          holds(() => {
            expect(h.fold.seen.length).toBeGreaterThan(0);
          }),
        );
      },
    );

    expect(seen).toEqual(["default"]);
  });

  it("rotates the identity when the first turn's init names another session id", async () => {
    // The vendor's own id wins, whenever it states one — and it now states it
    // for the first time AFTER the start already announced the minted id.
    const h = harness();
    await h.engine.startSession(freshRequest());

    const seen = await pushedUpdates(
      h,
      (update) => (update.case === "identityRotated" ? update.value.vendorSessionId : undefined),
      async () => {
        h.queries[0]?.query.emit(initMessage({ sessionId: "22222222-2222-4222-8222-222222222222" }));
        await untilPushed(h.engine.pushes, "expect(h.fold.seen.length).toBeGreaterThan(0);", () =>
          holds(() => {
            expect(h.fold.seen.length).toBeGreaterThan(0);
          }),
        );
      },
    );

    expect(seen).toContain("22222222-2222-4222-8222-222222222222");
  });
});
/**
 * THE RETRY LABEL EVERY FAILED VENDOR START CARRIES.
 *
 * WHAT THIS GUARDS: the daemon retries a `vendor_start_failed` refusal on this
 * label alone (`endpoint_start_session.proto`), so each way a start can fail is
 * pinned to its bucket here, one row per settle site. The 2026-10-02 incident —
 * a relaunched child that did not answer `supportedModels` inside the liveness
 * bound — is the first row: it was never retried.
 */
describe("the retry label a failed vendor start carries", () => {
  const AMPLE = 60_000;

  /** An error result carrying the API status the SDK reports beside it. */
  function statusedErrorResult(status: number, words: string): SdkMessage {
    return {
      ...(errorResultMessage({ errors: [words] }) as unknown as Record<string, unknown>),
      api_error_status: status,
    } as unknown as SdkMessage;
  }

  describe("the liveness bound after starts it refused in a row", () => {
    const FAILED = "what the vendor emitted before the start failed";
    const ESCALATED = "the liveness bound refused the last starts in a row; this start gives the vendor longer to prove itself live";

    /** The bound the most recent failed start was given. */
    async function failedStartBound(h: Harness): Promise<unknown> {
      const before = logSinkMark();
      await h.engine.startSession(freshRequest());
      return logContextFor(before, FAILED)?.["bound_ms"];
    }

    it("gives the first start the base bound", async () => {
      // Arrange.
      const h = harness({ liveSignalTimeoutMs: 5, initTimeoutMs: AMPLE, holdLiveSignal: true });

      // Act.
      const bound = await failedStartBound(h);

      // Assert.
      expect(bound).toBe(5);
    });

    it("doubles the bound for the start after a miss", async () => {
      // Arrange.
      const h = harness({ liveSignalTimeoutMs: 5, initTimeoutMs: AMPLE, holdLiveSignal: true });
      await failedStartBound(h);

      // Act.
      const bound = await failedStartBound(h);

      // Assert.
      expect(bound).toBe(10);
    });

    it("doubles it again for each miss in a row", async () => {
      // Arrange.
      const h = harness({ liveSignalTimeoutMs: 5, initTimeoutMs: AMPLE, holdLiveSignal: true });
      await failedStartBound(h);
      await failedStartBound(h);

      // Act.
      const bound = await failedStartBound(h);

      // Assert.
      expect(bound).toBe(20);
    });

    it("never gives a start longer than the init bound", async () => {
      // Arrange.
      const h = harness({ liveSignalTimeoutMs: 5, initTimeoutMs: 12, holdLiveSignal: true });
      await failedStartBound(h);
      await failedStartBound(h);

      // Act.
      const bound = await failedStartBound(h);

      // Assert.
      expect(bound).toBe(12);
    });

    it("says so when a start gives the vendor longer", async () => {
      // Arrange.
      const h = harness({ liveSignalTimeoutMs: 5, initTimeoutMs: AMPLE, holdLiveSignal: true });
      await failedStartBound(h);
      const before = logSinkMark();

      // Act.
      await h.engine.startSession(freshRequest());

      // Assert.
      expect(logContextFor(before, ESCALATED)).toMatchObject({ bound_ms: 10, misses_in_a_row: 1 });
    });
  });

  it("labels a liveness-bound timeout retryable", async () => {
    // Arrange.
    const h = harness({ liveSignalTimeoutMs: 5, holdLiveSignal: true });

    // Act.
    const response = await h.engine.startSession(freshRequest());

    // Assert.
    expect(retryLabel(response)).toBe("retryable");
  });

  it("labels a refused liveness round-trip retryable", async () => {
    // Arrange.
    const h = harness({
      onQueryCreated: (query) => {
        query.supportedModels = () => Promise.reject(new Error("Query closed before response received"));
      },
    });

    // Act.
    const response = await h.engine.startSession(freshRequest());

    // Assert.
    expect(retryLabel(response)).toBe("retryable");
  });

  it("labels the init-silence timeout retryable", async () => {
    // Arrange.
    const h = harness({ initTimeoutMs: 5, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });

    // Act.
    const response = await h.engine.startSession(freshRequest());

    // Assert.
    expect(retryLabel(response)).toBe("retryable");
  });

  it("labels a stream that ENDED before the start settled retryable", async () => {
    // Arrange.
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());

    // Act.
    (await untilQuery(h, 0)).query.end();

    // Assert.
    expect(retryLabel(await pending)).toBe("retryable");
  });

  it("labels a stream that THREW before the start settled retryable", async () => {
    // Arrange.
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);

    // Act: one message unparks the loop, so the failure throws on the next pull.
    first.query.emit(hookResponse({ outcome: "success", output: "" }));
    first.query.fail(new Error("Claude Code process exited with code 1"));

    // Assert.
    expect(retryLabel(await pending)).toBe("retryable");
  });

  it.each([
    ["a refused resume", errorResultMessage({ errors: ["No conversation found with session ID: bf5fcae1"] }), "rejected"],
    ["a rejected credential", statusedErrorResult(401, "invalid x-api-key"), "rejected"],
    ["a missing model", statusedErrorResult(404, "model: claude-nope"), "rejected"],
    ["an overloaded API", statusedErrorResult(529, "Overloaded"), "retryable"],
    ["a server error", statusedErrorResult(500, "Internal server error"), "retryable"],
    ["a rate limit", statusedErrorResult(429, "Too many requests"), "retryable"],
    ["a network failure", errorResultMessage({ errors: ["getaddrinfo ENOTFOUND api.anthropic.com"] }), "retryable"],
  ] as const)("labels an opening error result from %s", async (_case, message, retry) => {
    // Arrange.
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());

    // Act.
    (await untilQuery(h, 0)).query.emit(message);

    // Assert.
    expect(retryLabel(await pending)).toBe(retry);
  });

  it.each([
    ["an expired OAuth session no status names", errorResultMessage({ errors: ["Failed to authenticate: OAuth session expired and could not be refreshed"] }), "authenticationFailed"],
    ["a credential rejected by status", statusedErrorResult(401, "invalid x-api-key"), "authenticationFailed"],
    ["a credential forbidden by status", statusedErrorResult(403, "forbidden"), "permissionDenied"],
    ["a missing model", statusedErrorResult(404, "model: claude-nope"), "notFound"],
    ["a refused resume", errorResultMessage({ errors: ["No conversation found with session ID: bf5fcae1"] }), "unmodeled"],
  ] as const)("types the API refusal of an opening rejected by %s", async (_case, message, kind) => {
    // Arrange.
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());

    // Act.
    (await untilQuery(h, 0)).query.emit(message);

    // Assert.
    expect(rejectedApiFailureKind(await pending)).toBe(kind);
  });

  it("types no API refusal on a start rejected because its child could not spawn", async () => {
    // Arrange.
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);

    // Act.
    first.spec.onChildExit?.({ code: null, signal: null, spawnErrno: "ENOENT" });
    first.query.emit(hookResponse({ outcome: "success", output: "" }));
    first.query.fail(new Error("Failed to spawn Claude Code process: spawn claude ENOENT"));

    // Assert.
    expect(rejectedApiFailureKind(await pending)).toBe("none");
  });

  it.each([
    ["ENOENT", "rejected"],
    ["EACCES", "rejected"],
    ["EAGAIN", "retryable"],
  ] as const)("labels a start whose child failed to spawn with %s %s", async (errno, retry) => {
    // Arrange.
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);

    // Act: the spawner reports the errno, then the SDK's iterator throws.
    first.spec.onChildExit?.({ code: null, signal: null, spawnErrno: errno });
    first.query.emit(hookResponse({ outcome: "success", output: "" }));
    first.query.fail(new Error(`Failed to spawn Claude Code process: spawn claude ${errno}`));

    // Assert.
    expect(retryLabel(await pending)).toBe(retry);
  });

  it("labels an exit-coded refused resume retryable, reading no stderr text", async () => {
    // Arrange.
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);

    // Act.
    first.spec.onStderr?.("No conversation found with session ID: bf5fcae1");
    first.spec.onChildExit?.({ code: 1, signal: null });
    first.query.end();

    // Assert.
    expect(retryLabel(await pending)).toBe("retryable");
  });

  it("labels a hook that blocked the opening rejected", async () => {
    // Arrange.
    const h = harness({ holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());

    // Act.
    (await untilQuery(h, 0)).query.emit(hookResponse({ outcome: "error", output: "not today" }));

    // Assert.
    expect(retryLabel(await pending)).toBe("rejected");
  });

  it("labels a query that could not be created rejected", async () => {
    // Arrange.
    const h = harness({ createQueryFailsFrom: 0 });

    // Act.
    const response = await h.engine.startSession(freshRequest());

    // Assert.
    expect(retryLabel(response)).toBe("rejected");
  });

  describe("on the failed start's own record", () => {
    const RECORD = "what the vendor emitted before the start failed";

    it("states the label the refusal carried", async () => {
      // Arrange.
      const h = harness({ liveSignalTimeoutMs: 5, holdLiveSignal: true });
      const before = logSinkMark();

      // Act.
      await h.engine.startSession(freshRequest());

      // Assert.
      expect(logContextFor(before, RECORD)?.["retry"]).toBe("retryable");
    });

    it("states how long the vendor took to prove itself live", async () => {
      // Arrange: the clock moves 40ms while the live signal is held.
      let now = 1_000_000;
      const h = harness({ clock: () => now, holdLiveSignal: true, initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE });
      const before = logSinkMark();
      const pending = h.engine.startSession(freshRequest());
      const first = await untilQuery(h, 0);

      // Act.
      now += 40;
      first.query.releaseModels();
      await pending;

      // Assert.
      expect(
        logContextFor(before, "the vendor answered a control request, so the child is proven live and the start settles on it")?.[
          "answered_ms"
        ],
      ).toBe(40);
    });

    it("states how long the start ran before it failed", async () => {
      // Arrange: the clock moves 250ms between the start's first and last reads.
      let now = 1_000_000;
      const h = harness({
        clock: () => now,
        holdLiveSignal: true,
        initTimeoutMs: AMPLE,
        liveSignalTimeoutMs: AMPLE,
      });
      const before = logSinkMark();
      const pending = h.engine.startSession(freshRequest());
      const first = await untilQuery(h, 0);

      // Act.
      now += 250;
      first.query.end();
      await pending;

      // Assert.
      expect(logContextFor(before, RECORD)?.["elapsed_ms"]).toBe(250);
    });

    it("names the liveness bound that tripped, and its size", async () => {
      // Arrange.
      const h = harness({ liveSignalTimeoutMs: 5, holdLiveSignal: true });
      const before = logSinkMark();

      // Act.
      await h.engine.startSession(freshRequest());

      // Assert.
      const context = logContextFor(before, RECORD);
      expect({ bound: context?.["bound"], bound_ms: context?.["bound_ms"] }).toEqual({
        bound: "live_signal",
        bound_ms: 5,
      });
    });

    it("names the init-silence bound that tripped, and its size", async () => {
      // Arrange.
      const h = harness({ initTimeoutMs: 5, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
      const before = logSinkMark();

      // Act.
      await h.engine.startSession(freshRequest());

      // Assert.
      const context = logContextFor(before, RECORD);
      expect({ bound: context?.["bound"], bound_ms: context?.["bound_ms"] }).toEqual({
        bound: "init_silence",
        bound_ms: 5,
      });
    });

    it("names no bound when the start failed on an answer", async () => {
      // Arrange.
      const h = harness({ holdLiveSignal: true });
      const before = logSinkMark();
      const pending = h.engine.startSession(freshRequest());

      // Act.
      (await untilQuery(h, 0)).query.emit(hookResponse({ outcome: "error", output: "not today" }));
      await pending;

      // Assert.
      const context = logContextFor(before, RECORD);
      expect({ bound: context?.["bound"], bound_ms: context?.["bound_ms"] }).toEqual({ bound: "", bound_ms: -1 });
    });

    it("says the child was still alive when no exit was observed", async () => {
      // Arrange.
      const h = harness({ liveSignalTimeoutMs: 5, holdLiveSignal: true });
      const before = logSinkMark();

      // Act.
      await h.engine.startSession(freshRequest());

      // Assert.
      expect(logContextFor(before, RECORD)?.["vendor_child_alive"]).toBe(true);
    });

    it("states the child's exit code and signal when it exited before the start settled", async () => {
      // Arrange.
      const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
      const before = logSinkMark();
      const pending = h.engine.startSession(freshRequest());
      const first = await untilQuery(h, 0);

      // Act.
      first.spec.onChildExit?.({ code: null, signal: "SIGKILL" });
      first.query.end();
      await pending;

      // Assert.
      const context = logContextFor(before, RECORD);
      expect({
        alive: context?.["vendor_child_alive"],
        code: context?.["vendor_exit_code"],
        signal: context?.["vendor_exit_signal"],
      }).toEqual({ alive: false, code: -1, signal: "SIGKILL" });
    });

    it("states the errno of a child that failed to spawn", async () => {
      // Arrange.
      const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
      const before = logSinkMark();
      const pending = h.engine.startSession(freshRequest());
      const first = await untilQuery(h, 0);

      // Act.
      first.spec.onChildExit?.({ code: null, signal: null, spawnErrno: "ENOENT" });
      first.query.end();
      await pending;

      // Assert.
      expect(logContextFor(before, RECORD)?.["vendor_spawn_errno"]).toBe("ENOENT");
    });

    it("does not carry a previous attempt's child exit into a retry's record", async () => {
      // Arrange: attempt one's child exits; attempt two's stays up and times out.
      const h = harness({
        initTimeoutMs: AMPLE,
        liveSignalTimeoutMs: 5,
        holdLiveSignal: true,
      });
      const firstAttempt = h.engine.startSession(freshRequest());
      const first = await untilQuery(h, 0);
      first.spec.onChildExit?.({ code: 1, signal: null });
      first.query.end();
      await firstAttempt;
      const before = logSinkMark();

      // Act.
      await h.engine.startSession(freshRequest());

      // Assert.
      expect(logContextFor(before, RECORD)?.["vendor_child_alive"]).toBe(true);
    });
  });
});

/**
 * VETTING ITEM V1: A RETRYABLE START IS RETRIED ON THE SAME SHIM.
 *
 * The daemon's retry loop re-asks the SAME process (`StartSessionVendorStart-
 * Failed`: "A retryable failure leaves the shim able to take another
 * StartSession for the same session on the SAME process"). These drive the
 * grounded 2026-10-02 failure — a liveness probe that timed out — and then a
 * second StartSession whose probe answers, on one engine instance.
 */
describe("a start retried after its liveness probe timed out", () => {
  /** Hold the live signal on the FIRST query only, so the retry's answers. */
  const holdFirstOnly = {
    liveSignalTimeoutMs: 5,
    onQueryCreated: (query: ScriptedQuery, _spec: QuerySpec, index: number): void => {
      if (index === 0) query.holdModels();
    },
  };

  it("succeeds on a fresh start", async () => {
    // Arrange.
    const h = harness(holdFirstOnly);
    expect(retryLabel(await h.engine.startSession(freshRequest()))).toBe("retryable");

    // Act.
    const retried = await h.engine.startSession(freshRequest());

    // Assert.
    expect(retried.result.case).toBe("success");
  });

  it("re-announces the same conversation identity on a resume", async () => {
    // Arrange: an identity an earlier session established, and its transcript.
    const h = harness({ nowMs: 1_000_100, ...holdFirstOnly });
    mkdirSync(path.dirname(agentIdPath(h.stateDir, workspaceLockKey(h.cwd))), { recursive: true });
    writeFileSync(
      agentIdPath(h.stateDir, workspaceLockKey(h.cwd)),
      JSON.stringify({
        original_vendor_session_id: "established-by-an-earlier-session",
        workspace_key: workspaceLockKey(h.cwd),
        minted_at_ms: 1,
      }),
      "utf8",
    );
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    expect(retryLabel(await h.engine.startSession(resumeRequest("resume-1")))).toBe("retryable");

    // Act.
    const retried = await h.engine.startSession(resumeRequest("resume-1"));

    // Assert.
    expect({
      vendorSessionId:
        retried.result.case === "success" ? retried.result.value.session?.vendorSessionId : undefined,
      producer: h.persistence.producer,
    }).toEqual({ vendorSessionId: "resume-1", producer: "established-by-an-earlier-session" });
  });
});
describe("StartSession's remaining refusals", () => {
  it("refuses vendor_start_failed when the vendor answers nothing at all", async () => {
    // A CHILD THAT ANSWERS NEITHER ITS CONTROL CHANNEL NOR ITS STREAM. Without
    // a last-resort bound it would hold the verb open forever.
    const h = harness({ initTimeoutMs: 5, liveSignalTimeoutMs: 60_000, holdLiveSignal: true });

    expect(failureCause(await h.engine.startSession(freshRequest()))).toBe("vendorStartFailed");
  });

  it("names the bound it waited out when the vendor answers nothing at all", async () => {
    // A HANG THAT ANSWERS SAYS WHY. The daemon relays this detail verbatim, so
    // the bound that fired has to be in it.
    const h = harness({ initTimeoutMs: 5, liveSignalTimeoutMs: 60_000, holdLiveSignal: true });

    const response = await h.engine.startSession(freshRequest());

    expect(response.result.case === "failure" ? response.result.value.detail : "").toContain(
      "neither answered a control request nor said anything within 5ms",
    );
  });

  it("refuses at once when a hook blocks before the vendor's init", async () => {
    // THE GROUNDED CASE: a blocking `SessionStart:resume` hook, after which the
    // vendor says nothing more. Waiting out a bound for a refusal already in
    // hand is what left every boot bring-up hanging. The live signal is HELD so
    // the hook is what settles this start rather than a race with it.
    const h = harness({ holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());
    (await untilQuery(h, 0)).query.emit(hookResponse({ outcome: "error", output: "not today" }));

    expect(failureCause(await pending)).toBe("vendorStartFailed");
  });

  it("names the hook and its own reason when a hook blocks before the init", async () => {
    const h = harness({ holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());
    (await untilQuery(h, 0)).query.emit(hookResponse({ outcome: "error", output: "not today" }));

    const response = await pending;

    const detail = response.result.case === "failure" ? response.result.value.detail : "";
    expect(detail).toContain("SessionStart:resume");
    expect(detail).toContain("not today");
  });

  it("proceeds when a hook merely FAILS before the vendor's init", async () => {
    // A hook that gates nothing — no interpreter on PATH is the grounded one —
    // writes stderr and blocks nothing. The session opens as it always did.
    const h = harness();
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);
    first.query.emit(hookResponse({ outcome: "error", output: "", stderr: "powershell: not found" }));
    first.query.emit(initMessage({ sessionId: freshSessionId(first.spec) }));

    expect((await pending).result.case).toBe("success");
  });

  it("proceeds when a hook SUCCEEDS with output before the vendor's init", async () => {
    // A `SessionStart` hook's additional context is output, and output alone is
    // not a refusal.
    const h = harness();
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);
    first.query.emit(hookResponse({ outcome: "success", output: "extra context" }));
    first.query.emit(initMessage({ sessionId: freshSessionId(first.spec) }));

    expect((await pending).result.case).toBe("success");
  });

  it("leaves a hook that blocks AFTER the session opened to the turn it gates", async () => {
    // The start gate is closed once `init` landed: a `PreToolUse` refusal later
    // in the session is the turn's business, not the start's.
    const h = harness();
    await started(h);

    h.queries[0]?.query.emit(hookResponse({ hook_name: "PreToolUse:one", outcome: "error", output: "no" }));

    expect(h.exits).toEqual([]);
  });

  it("throws when StartSession reaches the engine with no source at all", async () => {
    const h = harness();

    await expect(
      h.engine.startSession(create(shimv1.StartSessionRequestSchema, {})),
    ).rejects.toThrow(/no source/);
  });

  it("proceeds without remediation when the caller named an arm the shim does not know", async () => {
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    const unset = create(conversationv1.SessionColdRemediationSchema, {});
    const pending = h.engine.startSession(resumeRequest("resume-1", unset));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));

    expect((await pending).result.case).toBe("success");
  });

  it("REFUSES the start when the vendor will not answer supportedModels", async () => {
    // THAT CALL IS THE START'S PROOF OF LIFE. A child that refuses it has not
    // shown it can take work, so the opening is a refusal that names the
    // vendor's own reason rather than a session with an empty picker.
    const h = harness({
      onQueryCreated: (query) => {
        query.supportedModels = () => Promise.reject(new Error("the vendor cannot list its models"));
      },
    });

    const response = await h.engine.startSession(freshRequest());

    expect(failureCause(response)).toBe("vendorStartFailed");
  });

  it("names the vendor's own reason when the live signal is refused", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.supportedModels = () => Promise.reject(new Error("the vendor cannot list its models"));
      },
    });

    const response = await h.engine.startSession(freshRequest());

    expect(response.result.case === "failure" ? response.result.value.detail : "").toContain(
      "the vendor did not prove itself live: the vendor cannot list its models",
    );
  });

  it("names the round-trip's bound when the vendor never answers supportedModels", async () => {
    // A BOUND THAT FIRES SAYS WHICH CALL AND HOW LONG. The daemon relays this
    // detail verbatim, and "the start failed" tells a reader nothing.
    const h = harness({ liveSignalTimeoutMs: 5, holdLiveSignal: true });

    const response = await h.engine.startSession(freshRequest());

    expect(response.result.case === "failure" ? response.result.value.detail : "").toContain(
      "the vendor did not answer supportedModels within 5ms",
    );
  });

  it("reports a supportedModels failure AFTER the start as a session fault", async () => {
    // ONCE THE START HAS SETTLED the catalog is an ordinary pulled fact again:
    // a read that fails raises the catalog's own component fault, which a
    // later read can lift, and takes nothing else down with it.
    let reads = 0;
    const h = harness({
      onQueryCreated: (query) => {
        query.supportedModels = async (): Promise<ModelInfoLike[]> => {
          reads += 1;
          if (reads === 1) return query.models;
          throw new Error("the vendor cannot list its models");
        };
      },
    });
    await started(h);
    const before = h.engine.pushes.faultCount;

    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    h.queries[0]?.query.emit(resultMessage());
    await untilPushed(h.engine.pushes, "expect(h.engine.pushes.faultCount).toBeGreaterThan(before);", () =>
      holds(() => {
        expect(h.engine.pushes.faultCount).toBeGreaterThan(before);
      }),
    );
  });
});

describe("the cold gate's COMPACT remediation", () => {
  /** A `compact` remediation over the whole conversation. */
  const compactRemediation = (): conversationv1.SessionColdRemediation =>
    create(conversationv1.SessionColdRemediationSchema, {
      remediation: {
        case: "compact",
        value: create(conversationv1.SessionColdCompactSchema, {
          scope: conversationv1.SessionCompactScope.ALL,
        }),
      },
    });

  it("WRITES the cut it held until the session had an identity", async () => {
    // The remediation runs before the identity is settled, so its page line
    // cannot be keyed yet — it waits rather than vanishing.
    const h = harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) emitSummary(query, "77777777-7777-4777-8777-777777777777");
      },
    });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    const pending = startCompacted(h, resumeRequest("resume-1", compactRemediation()));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    expect(contextCuts(h).map((cut) => cut.cut.case)).toEqual(["compacted"]);
  });

  it("KEYS the cut on the boundary it appended, so the sidecar's fold of that record is the same store entry", async () => {
    // TWO WRITES, ONE ENTRY. The sidecar folds the appended compact_boundary
    // into `session:context_cut:<its uuid>`; a cut keyed anywhere else is a
    // second entry, and the feed drew the compaction twice (2026-11-11).
    const h = harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) emitSummary(query, "77777777-7777-4777-8777-777777777777");
      },
    });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    const pending = startCompacted(h, resumeRequest("resume-1", compactRemediation()));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    const boundary = readFileSync(path.join(projectDir(h.configDir, h.cwd), "resume-1.jsonl"), "utf8")
      .trim()
      .split("\n")
      .map((line) => JSON.parse(line) as { subtype?: string; uuid?: string })
      .find((record) => record.subtype === "compact_boundary");
    const keys = contextCutWrites(h).map(({ entry }) => entry.upsertKey);
    expect(keys).toEqual([contextCutUpsertKey(boundary?.uuid ?? "")]);
  });

  it("refuses vendor_start_failed when the summarizing session ends in a failure subtype", async () => {
    const h = harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) {
          query.emit({
            ...(resultMessage("88888888-8888-4888-8888-888888888888") as unknown as Record<string, unknown>),
            subtype: "error_max_turns",
          } as never);
        }
      },
    });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

    expect(
      response.result.case === "failure" ? response.result.value.detail : undefined,
    ).toBe("the summarizing session ended as error_max_turns");
  });

  it("repairs an empty errored tool result before the summarizer reads the transcript", async () => {
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000, createInferenceFailsFrom: 0 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine(), emptyErrorResultLine()]);

    await h.engine.summarizeConversation(compactRequest("resume-1"));

    expect(readFileSync(transcriptPath(h.configDir, h.cwd, "resume-1"), "utf8")).toContain(DENIED_WITHOUT_REASON);
  });

  it("refuses when the summarizing session produced no summary", async () => {
    const h = harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) {
          query.emit({
            ...(resultMessage("99999999-9999-4999-8999-999999999999") as unknown as Record<string, unknown>),
            result: "",
          } as never);
        }
      },
    });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

    expect(
      response.result.case === "failure" ? response.result.value.detail : undefined,
    ).toBe("the summarizing session produced no summary");
  });

  it("refuses with the vendor's own words when the throwaway query cannot be created", async () => {
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000, createInferenceFailsFrom: 0 });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

    expect(
      response.result.case === "failure" ? response.result.value.detail : undefined,
    ).toBe("the vendor refused another inference call");
  });

  describe("labels the refusal by the compaction's own cause", () => {
    const COLD_NOW = 1_000_000 + 10 * 60 * 1000;

    it("labels an error result with no transient words rejected", async () => {
      // Arrange.
      const h = harness({
        nowMs: COLD_NOW,
        onInferenceCreated: (query, _spec, index) => {
          if (index === 0) query.emit(errorResultMessage({ errors: ["the budget is exhausted"] }));
        },
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

      // Act.
      const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert.
      expect(retryLabel(response)).toBe("rejected");
    });

    it("labels an overloaded error result retryable", async () => {
      // Arrange.
      const h = harness({
        nowMs: COLD_NOW,
        onInferenceCreated: (query, _spec, index) => {
          if (index !== 0) return;
          query.emit({
            ...(errorResultMessage({ errors: ["Overloaded"] }) as unknown as Record<string, unknown>),
            api_error_status: 529,
          } as unknown as SdkMessage);
        },
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

      // Act.
      const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert.
      expect(retryLabel(response)).toBe("retryable");
    });

    /** A success-subtype result that is an error: the vendor's failed API call. */
    function erroredSuccess(words: string, status?: number): SdkMessage {
      return {
        ...(resultMessage("99999999-9999-4999-8999-99999999999e") as unknown as Record<string, unknown>),
        is_error: true,
        result: words,
        ...(status === undefined ? {} : { api_error_status: status }),
      } as unknown as SdkMessage;
    }

    it("refuses a success-subtype result that is an error instead of taking it as the summary", async () => {
      // Arrange.
      const h = harness({
        nowMs: COLD_NOW,
        onInferenceCreated: (query, _spec, index) => {
          if (index === 0) query.emit(erroredSuccess("API Error: 400 prompt is too long"));
        },
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

      // Act.
      const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert.
      expect(response.result.case === "failure" ? response.result.value.detail : undefined).toBe(
        "the summarizing session ended with an error result: API Error: 400 prompt is too long",
      );
    });

    it("writes no compaction to the transcript for an error result", async () => {
      // Arrange.
      const h = harness({
        nowMs: COLD_NOW,
        onInferenceCreated: (query, _spec, index) => {
          if (index === 0) query.emit(erroredSuccess("API Error: Connection error."));
        },
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
      const transcript = transcriptPath(h.configDir, h.cwd, "resume-1");
      const before = readFileSync(transcript, "utf8");

      // Act.
      await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert.
      expect(readFileSync(transcript, "utf8")).toBe(before);
    });

    it.each([
      ["a connection error", "API Error: Connection error.", undefined, "retryable"],
      ["an overloaded API", "API Error: Overloaded", 529, "retryable"],
      ["a rejected request", "API Error: 400 prompt is too long", 400, "rejected"],
    ] as const)("labels a success-subtype error result from %s", async (_case, words, status, retry) => {
      // Arrange.
      const h = harness({
        nowMs: COLD_NOW,
        onInferenceCreated: (query, _spec, index) => {
          if (index === 0) query.emit(erroredSuccess(words, status));
        },
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

      // Act.
      const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert.
      expect(retryLabel(response)).toBe(retry);
    });

    it("types the API refusal of a summarizer whose credential was rejected", async () => {
      // Arrange.
      const h = harness({
        nowMs: COLD_NOW,
        onInferenceCreated: (query, _spec, index) => {
          if (index === 0) query.emit(erroredSuccess("Failed to authenticate: OAuth session expired and could not be refreshed"));
        },
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

      // Act.
      const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert.
      expect(rejectedApiFailureKind(response)).toBe("authenticationFailed");
    });

    it("types no API refusal on a summary that came back empty", async () => {
      // Arrange.
      const h = harness({
        nowMs: COLD_NOW,
        onInferenceCreated: (query, _spec, index) => {
          if (index !== 0) return;
          query.emit({
            ...(resultMessage("99999999-9999-4999-8999-999999999991") as unknown as Record<string, unknown>),
            result: "",
          } as never);
        },
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

      // Act.
      const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert.
      expect(rejectedApiFailureKind(response)).toBe("none");
    });

    it("labels a result that summarized nothing rejected", async () => {
      // Arrange.
      const h = harness({
        nowMs: COLD_NOW,
        onInferenceCreated: (query, _spec, index) => {
          if (index !== 0) return;
          query.emit({
            ...(resultMessage("99999999-9999-4999-8999-999999999990") as unknown as Record<string, unknown>),
            result: "",
          } as never);
        },
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

      // Act.
      const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert.
      expect(retryLabel(response)).toBe("rejected");
    });

    it("labels a stream that ended with no result retryable", async () => {
      // Arrange.
      const h = harness({
        nowMs: COLD_NOW,
        onInferenceCreated: (query, _spec, index) => {
          if (index === 0) query.end();
        },
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

      // Act.
      const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert.
      expect(retryLabel(response)).toBe("retryable");
    });

    it("labels a stream that threw retryable", async () => {
      // Arrange.
      const h = harness({
        nowMs: COLD_NOW,
        onInferenceCreated: (query, _spec, index) => {
          if (index === 0) query.fail(new Error("Claude Code process exited with code 1"));
        },
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

      // Act.
      const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert.
      expect(retryLabel(response)).toBe("retryable");
    });

    it("labels a throwaway query that could not be created rejected", async () => {
      // Arrange.
      const h = harness({ nowMs: COLD_NOW, createInferenceFailsFrom: 0 });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

      // Act.
      const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert.
      expect(retryLabel(response)).toBe("rejected");
    });

    it("records the label on the refusal's own line", async () => {
      // Arrange.
      const h = harness({
        nowMs: COLD_NOW,
        onInferenceCreated: (query, _spec, index) => {
          if (index === 0) query.end();
        },
      });
      writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
      const before = logSinkMark();

      // Act.
      await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert.
      expect(logContextFor(before, "refused SummarizeConversation: the summarizer did not complete")?.["retry"]).toBe(
        "retryable",
      );
    });
  });

  /** A `pay` remediation: the caller elects to pay for the cold read. */
  const payRemediation = (): conversationv1.SessionColdRemediation =>
    create(conversationv1.SessionColdRemediationSchema, {
      remediation: { case: "pay", value: create(conversationv1.SessionColdPaySchema, {}) },
    });

  /**
   * Watch every `compaction_progress` frame the engine pushes, IN ORDER, and
   * interleave it with whatever else the caller records in `timeline`.
   *
   * The fan-out's own subscriber is an async iterator, so a frame it delivers
   * cannot be ordered against a synchronous event like "the summarizing query
   * was created". The push itself can: it happens on the engine's own stack.
   */
  function watchPhases(
    h: Harness,
    timeline: string[],
  ): { frames: conversationv1.SessionCompactionProgress[] } {
    const frames: conversationv1.SessionCompactionProgress[] = [];
    const real = h.engine.pushes.push.bind(h.engine.pushes);
    vi.spyOn(h.engine.pushes, "push").mockImplementation((update) => {
      if (update.update.case === "compactionProgress") {
        frames.push(update.update.value);
        timeline.push(conversationv1.SessionCompactionPhase[update.update.value.phase]);
      }
      return real(update);
    });
    return { frames };
  }

  /**
   * A cold resume, driven to its own answer.
   *
   * `queryIndex` is which created query is the REAL session's: the `compact`
   * answer's summarizer is a headless inference call and no query at all, so
   * the session's own query is the first either way.
   */
  async function coldResume(
    h: Harness,
    remediation: conversationv1.SessionColdRemediation,
    queryIndex: number,
  ): Promise<shimv1.StartSessionResponse> {
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    const request = resumeRequest("resume-1", remediation);
    const pending =
      remediation.remediation.case === "compact" ? startCompacted(h, request) : h.engine.startSession(request);
    (await untilQuery(h, queryIndex)).query.emit(initMessage({ sessionId: "resume-1" }));
    return pending;
  }

  /** The same, for the `compact` answer this suite is about. */
  const compactedResume = (h: Harness): Promise<shimv1.StartSessionResponse> =>
    coldResume(h, compactRemediation(), 0);

  /** A harness whose throwaway summarizing query answers with a summary. */
  const summarizing = (timeline?: string[]): Harness =>
    harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      onInferenceCreated: (query, _spec, index) => {
        if (index !== 0) return;
        timeline?.push("summarizing-query");
        emitSummary(query, "77777777-7777-4777-8777-777777777777");
      },
    });

  it("hands the session's own query the workspace's name", async () => {
    // Arrange
    const h = summarizing();

    // Act
    await compactedResume(h);

    // Assert: the summarizer is no query of the session's, so the session's is the one.
    expect(h.queries.map((q) => q.spec.workspaceName)).toEqual(["parser-fix"]);
  });

  it("pushes SUMMARIZING before the summarizing query is created", async () => {
    // Arrange: the compaction happens inside StartSession, so the frame that
    // says it started must precede the query that does the work — otherwise
    // the opening of the wait is unnarrated.
    const timeline: string[] = [];
    const h = summarizing(timeline);
    watchPhases(h, timeline);

    // Act
    await compactedResume(h);

    // Assert
    expect(timeline.slice(0, 2)).toEqual(["SUMMARIZING", "summarizing-query"]);
  });

  it("carries the transcript's own before figure on the SUMMARIZED frame", async () => {
    // Arrange
    const timeline: string[] = [];
    const h = summarizing();
    const watched = watchPhases(h, timeline);

    // Act
    await compactedResume(h);

    // Assert
    const summarized = watched.frames.find(
      (frame) => frame.phase === conversationv1.SessionCompactionPhase.SUMMARIZED,
    );
    expect(summarized?.tokensBefore).toBe(BigInt(FIXTURE_CONTEXT_TOKENS));
  });

  it("carries the summary's own output tokens as the SUMMARIZED after figure", async () => {
    // Arrange: what remains in context after the cut IS the summary, so its
    // output tokens are the only honest "after" figure the shim holds.
    const timeline: string[] = [];
    const h = summarizing();
    const watched = watchPhases(h, timeline);

    // Act
    await compactedResume(h);

    // Assert
    const summarized = watched.frames.find(
      (frame) => frame.phase === conversationv1.SessionCompactionPhase.SUMMARIZED,
    );
    expect(summarized?.tokensAfter).toBe(BigInt(2));
  });

  /** The phase frame named WHICH, as the engine pushed it. */
  const frameOf = (
    frames: conversationv1.SessionCompactionProgress[],
    which: conversationv1.SessionCompactionPhase,
  ): conversationv1.SessionCompactionProgress | undefined => frames.find((frame) => frame.phase === which);

  /** A harness whose summarizer runs on MODEL and spends USAGE. */
  const spending = (model: string, usage: Parameters<typeof resultMessage>[1]): Harness =>
    harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) emitSummary(query, "77777777-7777-4777-8777-777777777777", { model, usage });
      },
    });

  const SPEND_USAGE = { input_tokens: 3, cache_creation_input_tokens: 40_000, cache_read_input_tokens: 60_000, output_tokens: 1_200 };

  it("states no spend on the SUMMARIZING frame, before the summarizer has answered", async () => {
    // Arrange
    const h = spending("claude-sonnet-5", SPEND_USAGE);
    const watched = watchPhases(h, []);

    // Act
    await compactedResume(h);

    // Assert
    expect(frameOf(watched.frames, conversationv1.SessionCompactionPhase.SUMMARIZING)?.spend).toBeUndefined();
  });

  it("names the model the summarizing query's init stated on the SUMMARIZED frame", async () => {
    // Arrange
    const h = spending("claude-sonnet-5", SPEND_USAGE);
    const watched = watchPhases(h, []);

    // Act
    await compactedResume(h);

    // Assert
    expect(frameOf(watched.frames, conversationv1.SessionCompactionPhase.SUMMARIZED)?.spend?.model?.name).toBe(
      "claude-sonnet-5",
    );
  });

  it("states every token the summarizer spent on the SUMMARIZED frame, cache reads and writes included", async () => {
    // Arrange
    const h = spending("claude-sonnet-5", SPEND_USAGE);
    const watched = watchPhases(h, []);

    // Act
    await compactedResume(h);

    // Assert
    expect(frameOf(watched.frames, conversationv1.SessionCompactionPhase.SUMMARIZED)?.spend?.tokens).toBe(
      BigInt(3 + 40_000 + 60_000 + 1_200),
    );
  });

  it("restates the summarizer's spend on the RESUMING and STARTED frames", async () => {
    // Arrange
    const h = spending("claude-sonnet-5", SPEND_USAGE);
    const watched = watchPhases(h, []);

    // Act
    await compactedResume(h);

    // Assert
    const restated = [conversationv1.SessionCompactionPhase.RESUMING, conversationv1.SessionCompactionPhase.STARTED].map(
      (which) => {
        const spend = frameOf(watched.frames, which)?.spend;
        return [spend?.model?.name, spend?.tokens];
      },
    );
    expect(restated).toEqual([
      ["claude-sonnet-5", BigInt(101_203)],
      ["claude-sonnet-5", BigInt(101_203)],
    ]);
  });

  it("logs the summarizer's model and spend on the SUMMARIZED phase's line", async () => {
    // Arrange
    const h = spending("claude-sonnet-5", SPEND_USAGE);
    watchPhases(h, []);
    const before = logSinkMark();

    // Act
    await compactedResume(h);

    // Assert
    const context = logContextFor(
      before,
      "the cold gate's summary came back and the compaction boundary was appended to the transcript",
    );
    expect([context?.["summarizer_model"], context?.["summarizer_tokens"]]).toEqual(["claude-sonnet-5", 101_203]);
  });

  it("logs every phase with one field set, wherever the phase is said from", async () => {
    // Arrange: SUMMARIZED is said from the compaction, STARTED from
    // StartSession; one narrator says both.
    const h = spending("claude-sonnet-5", SPEND_USAGE);
    watchPhases(h, []);
    const before = logSinkMark();

    // Act
    await compactedResume(h);

    // Assert
    const fields = (said: string): string[] =>
      Object.keys(logContextFor(before, said) ?? {})
        .filter((key) => key !== "vendor_session_id")
        .sort();
    const started = fields("the session resumed from the cold gate's compaction is up");
    expect([started.includes("summarizer_tokens"), started]).toEqual([
      true,
      fields("the cold gate's summary came back and the compaction boundary was appended to the transcript"),
    ]);
  });

  it("fails the compaction when the summarizer answers without the init that names its model", async () => {
    // Arrange: the vendor opens every query with its init, so a summary with
    // none before it cannot say which model wrote it.
    const h = harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) query.emit(resultMessage("77777777-7777-4777-8777-777777777777"));
      },
    });
    const watched = watchPhases(h, []);
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    // Act
    const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    expect({
      result: response.result.case,
      error: frameOf(watched.frames, conversationv1.SessionCompactionPhase.FAILED)?.error,
      summarized: frameOf(watched.frames, conversationv1.SessionCompactionPhase.SUMMARIZED),
    }).toEqual({
      result: "failure",
      error: "the summarizing session answered without stating its model",
      summarized: undefined,
    });
  });

  it("states no spend on the FAILED frame", async () => {
    // Arrange
    const h = harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      onInferenceCreated: (query, _spec, index) => {
        if (index !== 0) return;
        query.emit(initMessage({ model: "claude-sonnet-5" }));
        query.emit({
          ...(resultMessage("88888888-8888-4888-8888-888888888888") as unknown as Record<string, unknown>),
          subtype: "error_max_turns",
        } as never);
      },
    });
    const watched = watchPhases(h, []);
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    expect(frameOf(watched.frames, conversationv1.SessionCompactionPhase.FAILED)?.spend).toBeUndefined();
  });

  it("pushes FAILED carrying the failure's own wording", async () => {
    // Arrange
    const timeline: string[] = [];
    const h = harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      onInferenceCreated: (query, _spec, index) => {
        if (index !== 0) return;
        query.emit({
          ...(resultMessage("88888888-8888-4888-8888-888888888888") as unknown as Record<string, unknown>),
          subtype: "error_max_turns",
        } as never);
      },
    });
    const watched = watchPhases(h, timeline);
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    const failed = watched.frames.find(
      (frame) => frame.phase === conversationv1.SessionCompactionPhase.FAILED,
    );
    expect(failed?.error).toBe("the summarizing session ended as error_max_turns");
  });

  it("pushes RESUMING then STARTED, in that order, once the compaction landed", async () => {
    // Arrange
    const timeline: string[] = [];
    const h = summarizing();
    watchPhases(h, timeline);

    // Act
    await compactedResume(h);

    // Assert
    expect(timeline).toEqual(["SUMMARIZING", "SUMMARIZED", "RESUMING", "STARTED"]);
  });

  it("restates the compaction's figures on the STARTED frame", async () => {
    // Arrange: `started` is pushed from StartSession, which never read the
    // transcript's size — it restates what the compaction measured.
    const timeline: string[] = [];
    const h = summarizing();
    const watched = watchPhases(h, timeline);

    // Act
    await compactedResume(h);

    // Assert
    const started_ = watched.frames.find(
      (frame) => frame.phase === conversationv1.SessionCompactionPhase.STARTED,
    );
    expect([started_?.tokensBefore, started_?.tokensAfter]).toEqual([
      BigInt(FIXTURE_CONTEXT_TOKENS),
      BigInt(2),
    ]);
  });

  it("pushes no compaction phase for a gate answered with PAY", async () => {
    // Arrange: `pay` cuts nothing, so a progress frame would narrate a
    // compaction that never happened.
    const timeline: string[] = [];
    const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000 });
    watchPhases(h, timeline);

    // Act
    await coldResume(h, payRemediation(), 0);

    // Assert
    expect(timeline).toEqual([]);
  });
});

describe("the summarizer's one failure shape", () => {
  it("builds every summarizer failure through summarizerFailure, never a literal of its own", () => {
    // A hand-rolled failure beside the helper would drift from it.
    const source = readFileSync(new URL("../../src/engine/session.ts", import.meta.url), "utf8");

    expect([/ok: false, error, retry, apiFailure, stream/.test(source), /summarizerFailure\(/.test(source)]).toEqual([false, true]);
  });
});

describe("SummarizeConversation's carry: a summary of another conversation", () => {
  /** SummarizeConversation's `carry` of `main-1`, on the carried model. */
  function carryRequest(): shimv1.SummarizeConversationRequest {
    const request = compactRequest("main-1", { model: "claude-haiku-4-5" });
    request.use = { case: "carry", value: create(shimv1.SummarizeConversationCarrySchema, { vendorSessionId: "main-1" }) };
    return request;
  }

  /** A harness whose first query, the summarizer, answers with `done`. */
  function summarizing(): Harness {
    const h = harness({
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) emitSummary(query, "77777777-7777-4777-8777-777777777771");
      },
    });
    writeTranscript(h.configDir, h.cwd, "bypass-1", [assistantLine()]);
    writeTranscript(h.configDir, h.cwd, "main-1", [assistantLine()]);
    return h;
  }

  it("answers the summary as carried", async () => {
    // Arrange
    const h = summarizing();

    // Act
    const response = await h.engine.summarizeConversation(carryRequest());

    // Assert
    const use = response.result.case === "success" ? response.result.value.use : undefined;
    expect(use?.case === "carried" ? use.value.text : "not carried").toBe("done");
  });

  it("summarizes the named conversation on a headless call that names no session", async () => {
    // Arrange
    const h = summarizing();

    // Act
    await h.engine.summarizeConversation(carryRequest());

    // Assert
    expect(Object.keys(h.inferences[0]?.spec ?? {}).sort()).toEqual(["abortController", "model", "prompt"]);
  });

  it("reads the named conversation's transcript into the summarizer's prompt", async () => {
    // Arrange
    const prompts: string[] = [];
    const h = harness({ onInferenceCreated: readingSummarizer(prompts) });
    writeTranscript(h.configDir, h.cwd, "main-1", [assistantLine({ message: { content: [{ type: "text", text: "main-1 said this" }] } })]);

    // Act
    await h.engine.summarizeConversation(carryRequest());

    // Assert
    expect(prompts[0]).toContain("Assistant:\nmain-1 said this");
  });

  it("refuses summarizer_failed rejected for a carried conversation with no transcript", async () => {
    // Arrange
    const h = harness();

    // Act
    const response = await h.engine.summarizeConversation(carryRequest());

    // Assert
    expect([retryLabel(response), response.result.case === "failure" ? response.result.value.detail : ""]).toEqual([
      "rejected",
      'no transcript exists for vendor session "main-1" in this workspace',
    ]);
  });

  it("logs the carried summary's failure with its cause", async () => {
    // Arrange
    const h = harness();
    const before = logSinkMark();

    // Act
    await h.engine.summarizeConversation(carryRequest());

    // Assert
    expect({
      level: logLevelFor(before, "the summary this resume carries did not complete"),
      cause: logContextFor(before, "the summary this resume carries did not complete")?.["cause"],
    }).toEqual({ level: "error", cause: 'no transcript exists for vendor session "main-1" in this workspace' });
  });

  it("asks the summarizer on the carried model", async () => {
    // Arrange
    const h = summarizing();

    // Act
    await h.engine.summarizeConversation(carryRequest());

    // Assert
    expect(h.inferences[0]?.spec.model).toBe("claude-haiku-4-5");
  });

  it("leaves the summarized conversation's transcript as it was", async () => {
    // Arrange
    const h = summarizing();
    const transcript = transcriptPath(h.configDir, h.cwd, "main-1");
    const before = readFileSync(transcript, "utf8");

    // Act
    await h.engine.summarizeConversation(carryRequest());

    // Assert
    expect(readFileSync(transcript, "utf8")).toBe(before);
  });

  it("refuses summarizer_failed when the summary does not complete", async () => {
    // Arrange
    const h = harness({
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) query.emit(errorResultMessage({ errors: ["the budget is exhausted"] }));
      },
    });
    writeTranscript(h.configDir, h.cwd, "main-1", [assistantLine()]);

    // Act
    const response = await h.engine.summarizeConversation(carryRequest());

    // Assert
    expect(retryLabel(response)).toBe("rejected");
  });

  it("opens no session when the summary does not complete", async () => {
    // Arrange
    const h = harness({
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) query.emit(errorResultMessage({ errors: ["the budget is exhausted"] }));
      },
    });
    writeTranscript(h.configDir, h.cwd, "main-1", [assistantLine()]);

    // Act
    await h.engine.summarizeConversation(carryRequest());

    // Assert
    expect(h.queries).toHaveLength(0);
  });
});

describe("SummarizeConversation's compact, and the start that follows it", () => {
  /** A harness whose first query, the summarizer, answers with a summary. */
  function summarizing(): Harness {
    const h = harness({
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) emitSummary(query, "77777777-7777-4777-8777-777777777772");
      },
    });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    return h;
  }

  /** A `compact` remediation, as the start after the compaction names it. */
  const compact = (): conversationv1.SessionColdRemediation =>
    create(conversationv1.SessionColdRemediationSchema, {
      remediation: {
        case: "compact",
        value: create(conversationv1.SessionColdCompactSchema, { scope: conversationv1.SessionCompactScope.ALL }),
      },
    });

  it("answers compacted with the conversation's before figure and the summary's output tokens", async () => {
    // Arrange
    const h = summarizing();

    // Act
    const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    const use = response.result.case === "success" ? response.result.value.use : undefined;
    expect(use?.case === "compacted" ? [use.value.tokensBefore, use.value.tokensAfter] : "not compacted").toEqual([
      BigInt(FIXTURE_CONTEXT_TOKENS),
      BigInt(2),
    ]);
  });

  it("opens no session of its own", async () => {
    // Arrange
    const h = summarizing();

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert: the summarizer is a headless call, and no query at all.
    expect(h.queries).toHaveLength(0);
  });

  /** Every record of the transcript of VENDOR_SESSION_ID, in file order. */
  const transcriptRecords = (h: Harness, vendorSessionId = "resume-1"): Record<string, unknown>[] =>
    readFileSync(transcriptPath(h.configDir, h.cwd, vendorSessionId), "utf8")
      .trim()
      .split("\n")
      .map((line) => JSON.parse(line) as Record<string, unknown>);

  /** The summary record the compaction appended, as the transcript holds it. */
  const summaryRecord = (h: Harness): Record<string, unknown> | undefined =>
    transcriptRecords(h).find((record) => record["isCompactSummary"] === true);

  /** A user prompt record under PARENT, run under MODE. */
  const promptRecord = (uuid: string, parent: string | null, text: string, mode: string): Record<string, unknown> => ({
    type: "user",
    uuid,
    parentUuid: parent,
    permissionMode: mode,
    message: { role: "user", content: text },
  });

  it("builds the summarizer from a spec that names no session of the workspace's", async () => {
    // Arrange
    const h = summarizing();

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert: no binding, no profile, no workspace name -- nothing to resume or write.
    expect(Object.keys(h.inferences[0]?.spec ?? {}).sort()).toEqual(["abortController", "prompt"]);
  });

  it("appends the compaction's two records to the transcript and nothing else", async () => {
    // Arrange
    const h = summarizing();
    const before = transcriptRecords(h);

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    const after = transcriptRecords(h);
    expect([after.slice(0, before.length), after.slice(before.length).map((record) => record["subtype"] ?? record["type"])]).toEqual([
      before,
      ["compact_boundary", "user"],
    ]);
  });

  it("renders the conversation into the summarizer's prompt, ahead of the compaction's instruction", async () => {
    // Arrange
    const prompts: string[] = [];
    const h = harness({ onInferenceCreated: readingSummarizer(prompts) });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    expect(prompts).toEqual([
      "The conversation to summarize:\n\n<conversation>\nAssistant:\nThe parser fix is in.\n</conversation>\n\n" +
        compactionPrompt(conversationv1.SessionCompactScope.ALL),
    ]);
  });

  it("states the session's own mode on the summary record", async () => {
    // Arrange
    const h = summarizing();
    writeTranscript(h.configDir, h.cwd, "resume-1", [promptRecord("p1", null, "fix the parser", "acceptEdits"), assistantLine({ parentUuid: "p1" })]);

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    expect(summaryRecord(h)?.["permissionMode"]).toBe("acceptEdits");
  });

  it("states the live chain's mode on the summary record, never a rolled-back turn's", async () => {
    // Arrange: turn-2 ran under bypassPermissions and was rolled back.
    const h = summarizing();
    writeTranscript(h.configDir, h.cwd, "resume-1", [
      promptRecord(promptVendorUuid("turn-1"), null, "fix the parser", "acceptEdits"),
      assistantLine({ uuid: "a1", parentUuid: promptVendorUuid("turn-1") }),
      promptRecord(promptVendorUuid("turn-2"), "a1", "delete everything", "bypassPermissions"),
      assistantLine({ uuid: "a2", parentUuid: promptVendorUuid("turn-2") }),
    ]);

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1", { rolledBackTurns: ["turn-2"] }));

    // Assert
    expect(summaryRecord(h)?.["permissionMode"]).toBe("acceptEdits");
  });

  it("states the shim's default mode on the summary record when no record names one", async () => {
    // Arrange
    const h = summarizing();

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    expect(summaryRecord(h)?.["permissionMode"]).toBe("auto");
  });

  it("leaves the transcript, and so its mode, untouched when the summary is cut short", async () => {
    // Arrange: the 2026-11-15 failure -- the summarizer's call ended before
    // its answer. It once left `plan` as the transcript's last mode.
    const h = harness({
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) query.end();
      },
    });
    writeTranscript(h.configDir, h.cwd, "resume-1", [promptRecord("p1", null, "fix the parser", "acceptEdits"), assistantLine({ parentUuid: "p1" })]);
    const before = readFileSync(transcriptPath(h.configDir, h.cwd, "resume-1"), "utf8");

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    expect(readFileSync(transcriptPath(h.configDir, h.cwd, "resume-1"), "utf8")).toBe(before);
  });

  it("refuses summarizer_failed rejected for a conversation that says nothing", async () => {
    // Arrange: a transcript of usage alone, which renders no text.
    const h = summarizing();
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine({ message: { model: "claude-opus-5" } })]);

    // Act
    const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    expect([retryLabel(response), response.result.case === "failure" ? response.result.value.detail : "", h.inferences.length]).toEqual([
      "rejected",
      "the conversation holds nothing to summarize",
      0,
    ]);
  });

  it("refuses summarizer_failed rejected for a live chain that cannot be read", async () => {
    // Arrange: a chain that loops back on itself.
    const h = summarizing();
    writeTranscript(h.configDir, h.cwd, "resume-1", [
      promptRecord(promptVendorUuid("turn-0"), "a0", "fix the parser", "default"),
      assistantLine({ uuid: "a0", parentUuid: promptVendorUuid("turn-0") }),
    ]);

    // Act
    const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    expect([retryLabel(response), response.result.case === "failure" ? response.result.value.detail : ""]).toEqual([
      "rejected",
      `the transcript to summarize could not be read: the chain loops back to a0`,
    ]);
  });

  it("refuses summarizer_failed rejected for a conversation rolled back to empty", async () => {
    // Arrange: the rolled-back prompt opens the conversation, so nothing of it is live.
    const h = summarizing();
    writeTranscript(h.configDir, h.cwd, "resume-1", [
      promptRecord(promptVendorUuid("turn-0"), null, "fix the parser", "default"),
      assistantLine({ uuid: "a0", parentUuid: promptVendorUuid("turn-0") }),
    ]);

    // Act
    const response = await h.engine.summarizeConversation(compactRequest("resume-1", { rolledBackTurns: ["turn-0"] }));

    // Assert
    expect([retryLabel(response), response.result.case === "failure" ? response.result.value.detail : ""]).toEqual([
      "rejected",
      "the conversation holds nothing to summarize",
    ]);
  });

  it("logs a conversation that says nothing on the refusal's own line", async () => {
    // Arrange
    const h = summarizing();
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine({ message: { model: "claude-opus-5" } })]);
    const before = logSinkMark();

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    expect(logContextFor(before, "refused SummarizeConversation: the summarizer did not complete")).toMatchObject({
      vendor_session_id: "resume-1",
      retry: "rejected",
      cause: "the conversation holds nothing to summarize",
    });
  });

  describe("a conversation larger than one call reads", () => {
    /** Two prompts that together exceed one part, so the conversation is read in two. */
    const overWindow = (h: Harness): void => {
      const half = "x".repeat(SUMMARY_PART_CHARS / 2 + 1);
      writeTranscript(h.configDir, h.cwd, "resume-1", [
        promptRecord("p1", null, `first ${half}`, "default"),
        assistantLine({ uuid: "a1", parentUuid: "p1" }),
        promptRecord("p2", "a1", `second ${half}`, "default"),
        assistantLine({ uuid: "a2", parentUuid: "p2" }),
      ]);
    };

    it("summarizes the conversation in parts, oldest first", async () => {
      // Arrange
      const prompts: string[] = [];
      const h = harness({ onInferenceCreated: readingSummarizer(prompts, (index) => `summary-${index}`) });
      overWindow(h);

      // Act
      await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert
      expect(prompts.map((prompt) => [prompt.includes("User:\nfirst "), prompt.includes("User:\nsecond ")])).toEqual([
        [true, false],
        [false, true],
      ]);
    });

    it("carries the summary so far into the next part", async () => {
      // Arrange
      const prompts: string[] = [];
      const h = harness({ onInferenceCreated: readingSummarizer(prompts, (index) => `summary-${index}`) });
      overWindow(h);

      // Act
      await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert
      expect(prompts[1]).toContain("<summary_so_far>\nsummary-0\n</summary_so_far>");
    });

    it("appends the last part's summary as the compaction's", async () => {
      // Arrange
      const prompts: string[] = [];
      const h = harness({ onInferenceCreated: readingSummarizer(prompts, (index) => `summary-${index}`) });
      overWindow(h);

      // Act
      await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert
      expect((summaryRecord(h)?.["message"] as { content?: string } | undefined)?.content?.endsWith("summary-1")).toBe(true);
    });

    it("states every part's spend as the summarizer's", async () => {
      // Arrange: each part spends 1 input and 2 output tokens.
      const prompts: string[] = [];
      const h = harness({ onInferenceCreated: readingSummarizer(prompts) });
      overWindow(h);
      const before = logSinkMark();

      // Act
      await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert
      expect(
        logContextFor(before, "the cold gate's summary came back and the compaction boundary was appended to the transcript")?.[
          "summarizer_tokens"
        ],
      ).toBe(6);
    });

    it("names the failed part in the refusal", async () => {
      // Arrange
      const prompts: string[] = [];
      const reading = readingSummarizer(prompts);
      const h = harness({
        onInferenceCreated: (query, spec, index) => {
          if (index === 1) query.end();
          else reading(query, spec, index);
        },
      });
      overWindow(h);

      // Act
      const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert
      expect([retryLabel(response), response.result.case === "failure" ? response.result.value.detail : ""]).toEqual([
        "retryable",
        "part 2 of 2: the summarizing session produced no summary",
      ]);
    });

    it("writes nothing to the transcript when a part fails", async () => {
      // Arrange
      const prompts: string[] = [];
      const reading = readingSummarizer(prompts);
      const h = harness({
        onInferenceCreated: (query, spec, index) => {
          if (index === 1) query.end();
          else reading(query, spec, index);
        },
      });
      overWindow(h);
      const before = readFileSync(transcriptPath(h.configDir, h.cwd, "resume-1"), "utf8");

      // Act
      await h.engine.summarizeConversation(compactRequest("resume-1"));

      // Assert
      expect(readFileSync(transcriptPath(h.configDir, h.cwd, "resume-1"), "utf8")).toBe(before);
    });
  });

  it("refuses unknown_session for a conversation with no transcript", async () => {
    // Arrange
    const h = harness();

    // Act
    const response = await h.engine.summarizeConversation(compactRequest("never-written"));

    // Assert
    expect(response.result.case === "failure" ? response.result.value.cause.case : "not a failure").toBe("unknownSession");
  });

  it("asks no summarizer for a conversation with no transcript", async () => {
    // Arrange
    const h = harness();

    // Act
    await h.engine.summarizeConversation(compactRequest("never-written"));

    // Assert
    expect(h.inferences).toHaveLength(0);
  });

  it("refuses already_started once the shim's session has started", async () => {
    // Arrange
    const h = summarizing();
    const pending = h.engine.startSession(freshRequest());
    (await untilQuery(h, 0)).query.emit(initMessage());
    await pending;

    // Act
    const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    expect(response.result.case === "failure" ? response.result.value.cause.case : "not a failure").toBe("alreadyStarted");
  });

  it("labels a summarizer the network failed retryable on the network", async () => {
    // Arrange
    const h = harness({
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) query.fail(new Error("getaddrinfo ENOTFOUND api.anthropic.com"));
      },
    });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    // Act
    const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Assert
    const retry = vendorFailure(response)?.retry;
    expect(retry?.case === "retryable" ? retry.value.cause.case : "not retryable").toBe("network");
  });

  it("states the request's model on the SUMMARIZING phase's line, before the summarizer answers", async () => {
    // Arrange
    const h = summarizing();
    const before = logSinkMark();

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1", { model: "claude-haiku-5-5" }));

    // Assert
    expect(logContextFor(before, "the cold gate is summarizing the conversation on a headless inference call")?.["requested_model"]).toBe(
      "claude-haiku-5-5",
    );
  });

  it("asks the summarizer on the request's model", async () => {
    // Arrange
    const h = summarizing();

    // Act
    await h.engine.summarizeConversation(compactRequest("resume-1", { model: "claude-haiku-5-5" }));

    // Assert
    expect(h.inferences[0]?.spec.model).toBe("claude-haiku-5-5");
  });

  it("fails a start naming compact that no compaction on this shim preceded", async () => {
    // Arrange
    const h = summarizing();

    // Act
    const started = h.engine.startSession(resumeRequest("resume-1", compact()));

    // Assert
    await expect(started).rejects.toThrow(/no SummarizeConversation on this shim compacted it/);
  });

  it("logs the start naming a compaction this shim never made as an invariant violation", async () => {
    // Arrange
    const h = summarizing();
    const before = logSinkMark();

    // Act
    await h.engine.startSession(resumeRequest("resume-1", compact())).catch(() => undefined);

    // Assert
    expect(
      logContextFor(before, "refused StartSession: its compact remediation names a compaction this shim never made")?.[
        "invariant_violation"
      ],
    ).toBe("a compact start follows a compaction of the same conversation on the same shim");
  });

  it("fails a start naming compact for a conversation other than the one compacted", async () => {
    // Arrange
    const h = summarizing();
    writeTranscript(h.configDir, h.cwd, "other-1", [assistantLine()]);
    await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Act
    const started = h.engine.startSession(resumeRequest("other-1", compact()));

    // Assert
    await expect(started).rejects.toThrow(/no SummarizeConversation on this shim compacted it/);
  });

  it("asks the start no summarizer: its only query is the session's own", async () => {
    // Arrange
    const h = summarizing();
    await h.engine.summarizeConversation(compactRequest("resume-1"));

    // Act
    const pending = h.engine.startSession(resumeRequest("resume-1", compact()));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    // Assert
    expect([h.queries.length, h.inferences.length]).toEqual([1, 1]);
  });

  it("compacts a WARM context the start then resumes", async () => {
    // A SET REMEDIATION IS CARRIED OUT WARM OR COLD: the compacted fork a
    // queue-bypass switch owes is warm, and its first start compacts it.
    // Arrange
    const h = summarizing();

    // Act
    const pending = startCompacted(h, resumeRequest("resume-1", compact()));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    // Assert
    expect(contextCuts(h).map((cut) => cut.cut.case)).toEqual(["compacted"]);
  });
});

describe("reconciliation when the record cannot describe the work", () => {
  it("leaves a live run live when the book cannot be read: nothing states it ran in the CLI process", async () => {
    // Arrange.
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("b01")],
    });
    h.persistence.openError = new PersistenceError("store_unavailable", "the store is down");

    // Act.
    await started(h);

    // Assert.
    expect(h.persistence.buffered.filter((entry) => entry.upsertKey.includes("b01"))).toEqual([]);
  });

  it("closes a SPAWN the book describes as a subagent, not as a shell run", async () => {
    // The kind comes from what the book says the unit was; closing a spawn as a
    // shell would put a bash terminal on a subagent's own unit.
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("toolu_spawn")],
    });
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries: [
        create(conversationv1.HistoryEntryAtSchema, {
          at: create(conversationv1.HistoryPointerSchema, { value: "1" }),
          entry: create(conversationv1.HistoryEntrySchema, {
            entry: {
              case: "agentFrame",
              value: create(conversationv1.AgentFrameSchema, {
                result: {
                  case: "update",
                  value: create(conversationv1.AgentUpdateSchema, {
                    update: {
                      case: "activity",
                      value: create(conversationv1.AgentActivitySchema, {
                        activityId: create(conversationv1.AgentActivityIdSchema, {
                          value: "toolu_spawn",
                        }),
                        item: {
                          case: "subagent",
                          value: create(conversationv1.AgentSubagentSchema, {
                            result: {
                              case: "start",
                              value: create(conversationv1.AgentSubagentStartSchema, {}),
                            },
                          }),
                        },
                      }),
                    },
                  }),
                },
              }),
            },
          }),
        }),
      ],
      boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
    });

    await started(h);

    expect(
      h.persistence.buffered.some(
        (entry) => entry.source.discriminator === "activity.subagent.failure.lost.swept_up",
      ),
    ).toBe(true);
  });

  /** One book entry stating a unit's activity item, at pointer `at`. */
  function unitEntry(
    at: string,
    unit: string,
    item: conversationv1.AgentActivity["item"],
  ): conversationv1.HistoryEntryAt {
    return create(conversationv1.HistoryEntryAtSchema, {
      at: create(conversationv1.HistoryPointerSchema, { value: at }),
      entry: create(conversationv1.HistoryEntrySchema, {
        entry: {
          case: "agentFrame",
          value: create(conversationv1.AgentFrameSchema, {
            result: {
              case: "update",
              value: create(conversationv1.AgentUpdateSchema, {
                update: {
                  case: "activity",
                  value: create(conversationv1.AgentActivitySchema, {
                    activityId: create(conversationv1.AgentActivityIdSchema, { value: unit }),
                    item,
                  }),
                },
              }),
            },
          }),
        },
      }),
    });
  }
  const spawnStart: conversationv1.AgentActivity["item"] = {
    case: "subagent",
    value: create(conversationv1.AgentSubagentSchema, {
      result: { case: "start", value: create(conversationv1.AgentSubagentStartSchema, {}) },
    }),
  };
  const monitorStart: conversationv1.AgentActivity["item"] = {
    case: "monitor",
    value: create(conversationv1.AgentMonitorSchema, {
      result: { case: "start", value: create(conversationv1.AgentMonitorStartSchema, {}) },
    }),
  };

  it("closes a spawn that started before the newest page as a subagent", async () => {
    // A long session's live agent started pages ago; reading only the newest
    // page closed it as a shell run and the store relabelled it `bash`.
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("toolu_old_spawn")],
    });
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries: [unitEntry("9", "toolu_recent", monitorStart)],
      boundary: { case: "more", value: create(conversationv1.HistoryMoreSchema, {}) },
    });
    h.persistence.olderPages = [
      create(conversationv1.HistoryPageSchema, {
        entries: [unitEntry("1", "toolu_old_spawn", spawnStart)],
        boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
      }),
    ];

    await started(h);

    const discriminators = h.persistence.buffered.map((entry) => entry.source.discriminator);
    expect(discriminators).toContain("activity.subagent.failure.lost.swept_up");
    expect(discriminators).not.toContain("agent_bash.success.interrupted.lost.swept_up");
  });

  it("walks down from the oldest entry it already holds", async () => {
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("toolu_old_spawn")],
    });
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries: [unitEntry("9", "toolu_a", monitorStart), unitEntry("8", "toolu_b", monitorStart)],
      boundary: { case: "more", value: create(conversationv1.HistoryMoreSchema, {}) },
    });
    h.persistence.olderPages = [
      create(conversationv1.HistoryPageSchema, {
        entries: [unitEntry("1", "toolu_old_spawn", spawnStart)],
        boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
      }),
    ];

    await started(h);

    expect(h.persistence.olderPageAfter[0]).toBe("8");
  });

  it("reads no older page when the newest one describes every live unit", async () => {
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("toolu_spawn")],
    });
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries: [unitEntry("1", "toolu_spawn", spawnStart)],
      boundary: { case: "more", value: create(conversationv1.HistoryMoreSchema, {}) },
    });

    await started(h);

    expect(h.persistence.olderPageAfter).toEqual([]);
  });

  it("closes a MONITOR the book describes with the monitor's ended arm, not as a shell run", async () => {
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("toolu_watch")],
    });
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries: [unitEntry("1", "toolu_watch", monitorStart)],
      boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
    });

    await started(h);

    const discriminators = h.persistence.buffered.map((entry) => entry.source.discriminator);
    expect(discriminators).toContain("activity.monitor.ended.swept_up");
    expect(discriminators).not.toContain("agent_bash.success.interrupted.lost.swept_up");
  });

  it("restates the recorded start on the monitor it closes, so its card still draws", async () => {
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("toolu_watch")],
    });
    const armed = create(conversationv1.AgentMonitorStartSchema, { description: "watch the log" });
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries: [
        unitEntry("1", "toolu_watch", {
          case: "monitor",
          value: create(conversationv1.AgentMonitorSchema, { result: { case: "start", value: armed } }),
        }),
      ],
      boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
    });

    await started(h);

    const closed = h.persistence.buffered.find(
      (entry) => entry.source.discriminator === "activity.monitor.ended.swept_up",
    );
    const frame = closed?.item.kind === "frame" ? closed.item.frame : undefined;
    const update = (frame?.result.value as conversationv1.AgentUpdate | undefined)?.update;
    const monitor = (update?.value as conversationv1.AgentActivity | undefined)?.item.value as
      | conversationv1.AgentMonitor
      | undefined;
    expect((monitor?.result.value as conversationv1.AgentMonitorEnded | undefined)?.call?.description).toBe(
      "watch the log",
    );
  });

  it("neither re-adopts nor closes a live WORKFLOW run", async () => {
    // WORKFLOW IS KICKED this wave: a terminal written for one would close an
    // obligation nothing in this build owns.
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveWorkflows: [create(conversationv1.DetachedWorkIdSchema, { value: "w01" })],
    });

    const response = await started(h);

    expect(h.persistence.buffered).toEqual([]);
    expect(
      response.result.case === "success" ? response.result.value.session?.liveWork : undefined,
    ).toEqual([]);
  });
});

describe("the keep-alive beat that could not be recorded", () => {
  it("reports the failure as a keepalive_failed fault rather than losing the beat", async () => {
    const h = harness();
    await started(h);
    h.persistence.write = (): void => {
      throw new Error("the record plane refused the keep-alive prompt row");
    };
    const before = h.engine.pushes.faultCount;

    keepaliveNow(h);
    for (let attempt = 0; attempt < 50 && h.engine.pushes.faultCount === before; attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }

    expect(h.engine.pushes.faultCount).toBe(before + 1);
  });
});

describe("what this session will answer a watch about", () => {
  it("refuses a watch on the empty agent id", async () => {
    const h = harness();
    await started(h);

    const iterator = h.engine
      .watchAgent(
        create(shimv1.WatchAgentRequestSchema, {
          target: create(conversationv1.AgentIdSchema, { value: "" }),
        }),
      )[Symbol.asyncIterator]();

    await expect(iterator.next()).rejects.toThrow(/no agent by that id/);
  });

  it("answers a watch on a subagent the live table still holds", async () => {
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: "a01",
      tool_use_id: "toolu_live_agent",
      task_type: "local_agent",
      description: "explore",
      uuid: "00000000-0000-4000-8000-0000000000f1",
      session_id: "s",
    } as never);

    const iterator = h.engine
      .watchAgent(
        create(shimv1.WatchAgentRequestSchema, {
          target: create(conversationv1.AgentIdSchema, { value: "toolu_live_agent" }),
        }),
      )[Symbol.asyncIterator]();
    const first = await nextPush(iterator);
    await iterator.return?.();

    expect(first.frame.case).toBe("page");
  });

  it("answers a watch on a subagent that has since RETIRED", async () => {
    // A retired handle was still announced; refusing it would deny a consumer
    // the book of work that plainly happened.
    const h = harness();
    await started(h);
    const spawn = {
      type: "system",
      subtype: "task_started",
      task_id: "a02",
      tool_use_id: "toolu_retired_agent",
      task_type: "local_agent",
      description: "explore",
      uuid: "00000000-0000-4000-8000-0000000000f2",
      session_id: "s",
    } as never;
    await h.engine.onSdkMessage(spawn);
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_notification",
      task_id: "a02",
      status: "completed",
      uuid: "00000000-0000-4000-8000-0000000000f3",
      session_id: "s",
    } as never);

    const iterator = h.engine
      .watchAgent(
        create(shimv1.WatchAgentRequestSchema, {
          target: create(conversationv1.AgentIdSchema, { value: "toolu_retired_agent" }),
        }),
      )[Symbol.asyncIterator]();
    const first = await nextPush(iterator);
    await iterator.return?.();

    expect(first.frame.case).toBe("page");
  });
});

describe("the teardown's tails", () => {
  /** A one-entry page whose head pointer a conclusion can name. */
  function pageWithHead(pointer: string): conversationv1.HistoryPage {
    return create(conversationv1.HistoryPageSchema, {
      entries: [
        create(conversationv1.HistoryEntryAtSchema, {
          at: create(conversationv1.HistoryPointerSchema, { value: pointer }),
          entry: create(conversationv1.HistoryEntrySchema, {}),
        }),
      ],
      boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
    });
  }

  it("CONCLUDES an open tail through the book's head before the process ends", async () => {
    // The terminals are already durable, so the head names the last row the
    // consumer is owed; cutting the tail instead reads as a transport failure.
    const h = harness({ watcherConclusionBudgetMs: 25 });
    await started(h);
    h.persistence.page = pageWithHead("p-9");
    h.persistence.standingTail = true;
    const watching = h.engine
      .watchAgent(create(shimv1.WatchAgentRequestSchema, {}))[Symbol.asyncIterator]();
    await watching.next();

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(h.persistence.concludedThrough).toContain("p-9");
  });

  it("names where a tail stood when it does not end within its conclusion budget", async () => {
    // Arrange: the tail served through p-3 and never ends; the book's head is p-9.
    const h = harness({ watcherConclusionBudgetMs: 25 });
    await started(h);
    h.persistence.page = pageWithHead("p-9");
    h.persistence.standingTail = true;
    h.persistence.servedPointer = "p-3";
    const watching = h.engine
      .watchAgent(create(shimv1.WatchAgentRequestSchema, {}))[Symbol.asyncIterator]();
    await watching.next();
    const mark = logSinkMark();

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    const context = logContextFor(mark, "did not end within its conclusion budget");
    expect([context?.["concluded_through"], context?.["served_through"]]).toEqual(["p-9", "p-3"]);
  });

  it("names how a tail that does not end within its conclusion budget opened", async () => {
    // Arrange: the tail opened as a catch-up from p-q on a book whose newest
    // line was p-n, and never ends.
    const h = harness({ watcherConclusionBudgetMs: 25 });
    await started(h);
    h.persistence.page = pageWithHead("p-9");
    h.persistence.standingTail = true;
    h.persistence.newestAtOpen = "p-n";
    const watching = h.engine
      .watchAgent(
        create(shimv1.WatchAgentRequestSchema, {
          opening: {
            case: "knownThrough",
            value: create(conversationv1.HistoryPointerSchema, { value: "p-q" }),
          },
        }),
      )[Symbol.asyncIterator]();
    await watching.next();
    const mark = logSinkMark();

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    const context = logContextFor(mark, "did not end within its conclusion budget");
    expect([
      context?.["opening"],
      context?.["opened_through"],
      context?.["newest_at_open"],
      context?.["deferred"],
    ]).toEqual(["knownThrough", "p-q", "p-n", false]);
  });

  it("VOUCHES for the agent when reading the head, so a book never written is not asked for", async () => {
    // Arrange. A session killed before its first turn has an agent with no book,
    // and asking the store for one earns an `unknown_agent` refusal on every
    // such teardown.
    const h = harness({ watcherConclusionBudgetMs: 25 });
    await started(h);
    h.persistence.standingTail = true;
    const watching = h.engine
      .watchAgent(create(shimv1.WatchAgentRequestSchema, {}))[Symbol.asyncIterator]();
    await watching.next();

    // Act.
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert. The head read carried the producer's own answer, and it holds.
    expect(h.persistence.lastKnownAgent?.()).toBe(true);
  });

  it("reads the book's head with the HEAD-ONLY verb, so no watch token is minted and no line is read", async () => {
    // Arrange. The head read stands no tail, and the store cannot learn that a
    // page was abandoned — OpenAgentSession is unary and there is no close — so
    // a reading session opened here would leave a token nothing ever spends.
    // A page read would scan a page of frames for one pointer (2026-10-06).
    const h = harness({ watcherConclusionBudgetMs: 25 });
    await started(h);
    h.persistence.page = pageWithHead("p-9");
    h.persistence.standingTail = true;
    const watching = h.engine
      .watchAgent(create(shimv1.WatchAgentRequestSchema, {}))[Symbol.asyncIterator]();
    await watching.next();
    const openedBeforeTeardown = h.persistence.pagesOpened;

    // Act.
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert. The head arrived as a head-only read, and the teardown read no
    // page and opened no further reading session.
    expect([h.persistence.bookHeadReads, h.persistence.firstPageReads, h.persistence.pagesOpened]).toEqual([
      1,
      0,
      openedBeforeTeardown,
    ]);
  });

  it("concludes NOTHING for a tail that already ended on its own", async () => {
    const h = harness({ watcherConclusionBudgetMs: 25 });
    await started(h);
    h.persistence.page = pageWithHead("p-9");
    const watching = h.engine.watchAgent(
      create(shimv1.WatchAgentRequestSchema, {}),
    );
    for await (const _frame of watching) {
      // drained to completion, which is what disposes the watcher
    }

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(h.persistence.concludedThrough).toEqual([]);
  });

  it("finishes KillSession when a WatchBash stream never ends", async () => {
    // A LAST RESORT bound: a consumer that stopped pulling must not keep a
    // killed shim alive forever.
    const h = harness({ watcherConclusionBudgetMs: 25 });
    await started(h);
    h.persistence.openBashRun = () =>
      Promise.resolve({
        async *[Symbol.asyncIterator](): AsyncIterator<conversationv1.AgentBash> {
          await new Promise<void>(() => undefined);
        },
      });
    const watching = h.engine
      .watchBash(
        create(shimv1.WatchBashRequestSchema, {
          work: create(conversationv1.DetachedWorkIdSchema, { value: "toolu_never_ends" }),
        }),
      )[Symbol.asyncIterator]();
    void watching.next().catch(() => undefined);
    await new Promise((resolve) => setImmediate(resolve));

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    expect(response.result.case === "success" ? response.result.value.closed?.how.case : undefined).toBe(
      "idle",
    );
  });

  it("continues the teardown when the vendor refuses the interrupt", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.interrupt = () => Promise.reject(new Error("the vendor will not be interrupted"));
      },
    });
    await started(h);

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(h.queries[0]?.query.calls).toContain("close");
  });

  it("continues the teardown when a detached item cannot be stopped", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.stopTask = () => Promise.reject(new Error("the vendor cannot stop this task"));
      },
    });
    await started(h);
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: "t02",
      tool_use_id: "toolu_unstoppable",
      task_type: "local_bash",
      description: "sleep 600",
      uuid: "00000000-0000-4000-8000-0000000000f4",
      session_id: "s",
    } as never);

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    expect(
      h.persistence.buffered.some((entry) => entry.upsertKey === "bash:toolu_unstoppable:terminal"),
    ).toBe(true);
  });
});

describe("ending the process the session was serving", () => {
  it("says so rather than exiting when this build has no process to end", async () => {
    const h = harness({ withoutEndProcess: true });
    await started(h);

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(response.result.case).toBe("success");
    expect(h.exits).toEqual([]);
  });

  it("stands down NONZERO when the store never acked some rows", async () => {
    const h = harness();
    await started(h);
    h.persistence.lostRows = 3;

    expect(await h.engine.standDown("SIGTERM")).toBe(1);
  });
});

describe("SetSessionModel and SetSessionPermissionMode, refused by the vendor", () => {
  it("answers a deferred model change with the vendor's refusal at the turn boundary", async () => {
    // The caller has been waiting for exactly this moment; swallowing the
    // refusal would leave the daemon believing a change landed that never did.
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    const query = h.queries[0]?.query;
    if (query !== undefined) query.setModelRejects = new Error("the vendor refuses that model");
    const deferred = h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-haiku-4-5" }),
      }),
    );

    query?.emit(resultMessage("bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb"));
    const response = await deferred;

    expect(
      response.result.case === "failure" ? response.result.value.detail : undefined,
    ).toBe("the vendor refuses that model");
  });

  it("surfaces an immediate vendor refusal rather than reporting a model that is not in force", async () => {
    const h = harness();
    await started(h);
    const query = h.queries[0]?.query;
    if (query !== undefined) query.setModelRejects = new Error("the vendor refuses that model");

    const response = await h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-haiku-4-5" }),
      }),
    );

    expect(
      response.result.case === "failure" ? response.result.value.cause.case : undefined,
    ).toBe("vendorRefused");
  });

  it("throws when SetSessionPermissionMode reaches the engine with no mode", async () => {
    const h = harness();
    await started(h);

    await expect(
      h.engine.setSessionPermissionMode(create(shimv1.SetSessionPermissionModeRequestSchema, {})),
    ).rejects.toThrow(/no mode/);
  });
});

describe("the prompt stream the engine hands the vendor", () => {
  it("DELIVERS a submitted prompt through the push-to-pull bridge", async () => {
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);

    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    for (let attempt = 0; attempt < 50 && delivered.length === 0; attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }

    expect(delivered).toEqual(["go"]);
  });

  it("ENDS the vendor's prompt stream when the session stands down", async () => {
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);

    await h.engine.standDown("SIGTERM");
    for (let attempt = 0; attempt < 50 && !delivered.includes("<end>"); attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }

    expect(delivered).toEqual(["<end>"]);
  });
});

describe("compaction when no model is in effect", () => {
  it("passes NO model to the throwaway query, leaving the SDK's own default", async () => {
    const h = harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) emitSummary(query, "cccccccc-cccc-4ccc-8ccc-cccccccccccc");
      },
    });
    // A transcript whose records never named a model: nothing to recover, so
    // nothing to ask the summarizing query for either.
    writeTranscript(h.configDir, h.cwd, "resume-1", [
      assistantLine({
        message: {
          content: [{ type: "text", text: "The parser fix is in." }],
          usage: {
            input_tokens: 0,
            cache_creation_input_tokens: 0,
            cache_read_input_tokens: 500,
            cache_creation: { ephemeral_1h_input_tokens: 0, ephemeral_5m_input_tokens: 1 },
          },
        },
      }),
    ]);
    const remediation = create(conversationv1.SessionColdRemediationSchema, {
      remediation: {
        case: "compact",
        value: create(conversationv1.SessionColdCompactSchema, {
          scope: conversationv1.SessionCompactScope.ALL,
        }),
      },
    });
    const pending = startCompacted(h, resumeRequest("resume-1", remediation));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    expect(h.inferences[0]?.spec.model).toBeUndefined();
  });
});

describe("reconciliation against work the shim has already SEEN start", () => {
  it("re-adopts it without asking the vendor at all", async () => {
    // The live table already holds it, and a vendor round trip for something
    // this process watched begin would be asking about its own knowledge.
    const h = harness({
      onQueryCreated: (query, spec) => {
        query.emit(initMessage({ sessionId: spec.binding.kind === "fresh" ? spec.binding.sessionId : "" }));
        query.emit({
          type: "system",
          subtype: "task_started",
          task_id: "t10",
          tool_use_id: "toolu_seen",
          task_type: "local_bash",
          description: "sleep 600",
          uuid: "00000000-0000-4000-8000-000000000101",
          session_id: "s",
        } as never);
      },
    });
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("toolu_seen")],
    });

    await h.engine.startSession(freshRequest());

    expect(h.queries[0]?.query.calls).not.toContain("backgroundTasks:toolu_seen");
    expect(
      h.persistence.buffered.some((entry) => entry.upsertKey === "bash:toolu_seen:terminal"),
    ).toBe(false);
  });
});

// ---------------------------------------------------------------------------
// The arms a first pass left open.
// ---------------------------------------------------------------------------

/** The context of the first record since `from` whose message carries `needle`. */
function logContextFor(from: number, needle: string): Record<string, unknown> | undefined {
  return logRecordsSince(from).find((record) => record.message.includes(needle))?.context;
}

/** The LEVEL of the first record since `from` whose message carries `needle`. */
function logLevelFor(from: number, needle: string): string | undefined {
  return logRecordsSince(from).find((record) => record.message.includes(needle))?.level;
}

/** Every fault detail the session's diagnostics carried while `act` ran. */
async function faultDetailsWhile(h: Harness, act: () => Promise<void>): Promise<string[]> {
  const seen = await pushedUpdates(
    h,
    (update) => (update.case === "diagnostics" ? update.value : undefined),
    act,
  );
  const details: string[] = [];
  for (const diagnostics of seen) {
    if (diagnostics.health.case !== "unhealthy") continue;
    for (const fault of diagnostics.health.value.faults) details.push(fault.detail);
  }
  return details;
}

/**
 * A vendor failure that is not an `Error`.
 *
 * THE SDK IS A FOREIGN BOUNDARY. Nothing makes a rejected vendor promise carry
 * an `Error`, and every place the engine states a cause reads
 * `err instanceof Error ? err.message : String(err)` for exactly that reason.
 * A rejection that is a bare string must reach the record and the wire whole,
 * not as "[object Object]" and not as an empty detail.
 */
describe("a vendor failure that is not an Error", () => {
  it("carries a bare-string getContextUsage rejection into the fault", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.getContextUsage = () => Promise.reject("the context socket went away");
      },
    });

    const details = await faultDetailsWhile(h, async () => {
      await started(h);
    });

    expect(details).toContain("getContextUsage failed: the context socket went away");
  });

  it("carries a bare-string mcpServerStatus rejection into the fault", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.mcpServerStatus = () => Promise.reject("the mcp probe went away");
      },
    });

    const details = await faultDetailsWhile(h, async () => {
      await started(h);
    });

    expect(details).toContain("mcpServerStatus failed: the mcp probe went away");
  });

  it("carries a bare-string supportedModels rejection into the fault", async () => {
    // THE SECOND READ, not the first: the first IS the start's live signal, and
    // a bare-string rejection there is carried by the START's refusal instead
    // (its own test). This is the pulled-fact path, where the same string has
    // to reach the fault whole.
    let reads = 0;
    const h = harness({
      onQueryCreated: (query) => {
        query.supportedModels = async (): Promise<ModelInfoLike[]> => {
          reads += 1;
          if (reads === 1) return query.models;
          throw "the catalog endpoint went away";
        };
      },
    });
    await started(h);

    const details = await faultDetailsWhile(h, async () => {
      await h.engine.startTurn(
        create(shimv1.StartTurnRequestSchema, {
          turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
          said: textSaid("go"),
          origin: conversationv1.PromptOrigin.USER_SENT,
        }),
      );
      h.queries[0]?.query.emit(resultMessage());
      // The re-probe rides the turn's end asynchronously; the collector must
      // still be reading when its fault lands.
      await untilPushed(h.engine.pushes, "expect(reads).toBe(2);", () =>
        holds(() => {
          expect(reads).toBe(2);
        }),
      );
    });

    expect(details).toContain("supportedModels failed: the catalog endpoint went away");
  });

  it("carries a bare-string query-creation rejection into the StartSession refusal", async () => {
    const h = harness({ createQueryRejection: "the vendor binary is not on this box" });

    const response = await h.engine.startSession(freshRequest());

    expect(
      response.result.case === "failure" ? response.result.value.detail : undefined,
    ).toBe("the vendor binary is not on this box");
  });

  it("raises a SESSION claim failure that names no owner rather than answering conversation_owned", async () => {
    // Only a holder that found the lock held (LockHeldError) is a genuine
    // owner; anything else the claim throws is not a refusal the contract names.
    const h = harness({ lockRefusal: "the lock directory is gone" });

    await expect(h.engine.startSession(freshRequest())).rejects.toBe("the lock directory is gone");
  });

  it("raises a WORKSPACE claim failure that names no owner rather than answering conversation_owned", async () => {
    const h = harness({ workspaceLockRefusal: "the lock directory is gone" });

    await expect(h.engine.startSession(freshRequest())).rejects.toBe("the lock directory is gone");
  });

  it("carries a bare-string setModel rejection into the immediate refusal", async () => {
    const h = harness();
    await started(h);
    const query = h.queries[0]?.query;
    if (query !== undefined) query.setModel = () => Promise.reject("the model service went away");

    const response = await h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-haiku-4-5" }),
      }),
    );

    expect(
      response.result.case === "failure" ? response.result.value.detail : undefined,
    ).toBe("the model service went away");
  });

  it("carries a bare-string setModel rejection into the deferred refusal", async () => {
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    const query = h.queries[0]?.query;
    if (query !== undefined) query.setModel = () => Promise.reject("the model service went away");
    const deferred = h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-haiku-4-5" }),
      }),
    );

    query?.emit(resultMessage("cccccccc-cccc-4ccc-8ccc-cccccccccccc"));
    const response = await deferred;

    expect(
      response.result.case === "failure" ? response.result.value.detail : undefined,
    ).toBe("the model service went away");
  });

  it("carries a bare-string setPermissionMode rejection into the refusal", async () => {
    const h = harness();
    await started(h);
    const query = h.queries[0]?.query;
    if (query !== undefined) {
      query.setPermissionMode = () => Promise.reject("the permission service went away");
    }

    const response = await h.engine.setSessionPermissionMode(
      create(shimv1.SetSessionPermissionModeRequestSchema, {
        permissionMode: create(conversationv1.AgentPermissionModeSchema, {
          mode: { case: "plan", value: create(conversationv1.AgentPermissionModePlanSchema, {}) },
        }),
      }),
    );

    expect(
      response.result.case === "failure" ? response.result.value.detail : undefined,
    ).toBe("the permission service went away");
  });

  it("carries a bare-string iterator failure into query_died", async () => {
    const h = harness();
    const seen = await pushedUpdates(
      h,
      (update) => (update.case === "queryDied" ? update.value : undefined),
      async () => {
        await started(h);
        // The loop is PARKED in the iterator; a stream that merely ends under
        // a parked reader is an EOF, so a message unparks it first.
        h.queries[0]?.query.emit(assistantMessage("00000000-0000-4000-8000-0000000000f1"));
        h.queries[0]?.query.fail("the vendor stream went away" as unknown as Error);
        for (let attempt = 0; attempt < 50; attempt++) {
          await new Promise((resolve) => setImmediate(resolve));
        }
      },
    );
    const cause = seen[0]?.cause;

    expect(cause?.case === "iteratorFailure" ? cause.value.cause : undefined).toBe(
      "the vendor stream went away",
    );
  });

  it("carries a bare-string GetLiveWork rejection into the fault", async () => {
    const h = harness();
    h.persistence.liveWork = () => Promise.reject("the store socket went away");

    const details = await faultDetailsWhile(h, async () => {
      await started(h);
    });

    expect(details).toContain("GetLiveWork failed: the store socket went away");
  });

  it("logs a bare-string book-read rejection while reconciling", async () => {
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("b01")],
    });
    h.persistence.readFirstPage = () => Promise.reject("the store socket went away");
    const before = logSinkMark();

    await started(h);

    expect(logContextFor(before, "could not be read for reconciliation")?.cause).toBe(
      "the store socket went away",
    );
  });

  it("carries a bare-string keep-alive row failure into the fault", async () => {
    const h = harness();
    const details = await faultDetailsWhile(h, async () => {
      await started(h);
      const recorded = h.persistence.write.bind(h.persistence);
      h.persistence.write = (): void => {
        throw "the record plane went away";
      };
      const before = h.engine.pushes.faultCount;
      keepaliveNow(h);
      for (let attempt = 0; attempt < 50 && h.engine.pushes.faultCount === before; attempt++) {
        await new Promise((resolve) => setImmediate(resolve));
      }
      // Restored before the stand-down, which writes the shutdown terminal
      // through this same channel.
      h.persistence.write = recorded;
    });

    expect(details).toContain("the record plane went away");
  });

  it("carries a bare-string book-read rejection into the re-announcement fault", async () => {
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("b01")],
    });
    const details = await faultDetailsWhile(h, async () => {
      await started(h);
      await vendorRunsLive(h, "b01", "local_bash");
      h.persistence.readFirstPage = () => Promise.reject("the store socket went away");
      const watching = h.engine
        .watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
      await watching.next();
      await watching.next();
      await watching.return?.();
    });

    expect(details).toContain(
      "re-announcing live work for a new WatchSession failed: the store socket went away",
    );
  });

  it("logs a bare-string interrupt rejection during the teardown", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.interrupt = () => Promise.reject("the vendor went away");
      },
    });
    await started(h);
    // Live work, because an idle vendor is asked no interrupt at all.
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: "t08",
      tool_use_id: "toolu_interrupted",
      task_type: "local_bash",
      description: "sleep 600",
      uuid: "00000000-0000-4000-8000-0000000000f8",
      session_id: "s",
    } as never);
    const before = logSinkMark();

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    expect(logContextFor(before, "refused the interrupt during teardown")?.cause).toBe(
      "the vendor went away",
    );
  });

  it("logs a bare-string stopTask rejection during the teardown", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.stopTask = () => Promise.reject("the vendor went away");
      },
    });
    await started(h);
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: "t09",
      tool_use_id: "toolu_unstoppable",
      task_type: "local_bash",
      description: "sleep 600",
      uuid: "00000000-0000-4000-8000-0000000000f9",
      session_id: "s",
    } as never);
    const before = logSinkMark();

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    expect(logContextFor(before, "could not stop a detached item during teardown")?.cause).toBe(
      "the vendor went away",
    );
  });

  it("logs a bare-string head-read rejection while concluding a watcher", async () => {
    const h = harness({ watcherConclusionBudgetMs: 25 });
    await started(h);
    h.persistence.standingTail = true;
    const watching = h.engine
      .watchAgent(create(shimv1.WatchAgentRequestSchema, {}))[Symbol.asyncIterator]();
    await watching.next();
    h.persistence.readBookHead = () => Promise.reject("the store socket went away");
    const before = logSinkMark();

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(
      logContextFor(before, "could not read a book's head while concluding its watcher")?.cause,
    ).toBe("the store socket went away");
  });

  it("carries a bare-string throwaway-query rejection into the summary's refusal", async () => {
    const h = harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      createInferenceRejection: "the vendor binary is not on this box",
    });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);

    const response = await h.engine.summarizeConversation(compactRequest("resume-1"));

    expect(
      response.result.case === "failure" ? response.result.value.detail : undefined,
    ).toBe("the vendor binary is not on this box");
  });
});

/**
 * The push-to-pull bridge when the vendor is not already parked on it.
 *
 * `drainPrompts` pulls continuously, so the queue's own buffer is never used;
 * a real SDK pulls when it is ready, and what it is handed then is what these
 * cover.
 */
describe("the prompt queue's own buffer", () => {
  it("hands over a prompt submitted before the vendor pulled", async () => {
    const h = harness();
    await started(h);
    const spec = h.queries[0]?.spec;
    if (spec === undefined) throw new Error("no query");
    const prompts = spec.prompt[Symbol.asyncIterator]();

    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    const first = await nextPush(prompts);

    expect(first.message.content).toBe("go");
  });

  it("completes for a vendor that pulls only after the stand-down closed it", async () => {
    const h = harness();
    await started(h);
    const spec = h.queries[0]?.spec;
    if (spec === undefined) throw new Error("no query");
    const prompts = spec.prompt[Symbol.asyncIterator]();

    await h.engine.standDown("SIGTERM");

    expect((await prompts.next()).done).toBe(true);
  });
});

describe("the claims a build that injects none falls back to", () => {
  it("serves shim.v1 without taking either kernel claim before a session exists", async () => {
    // An INERT shim holds neither lock, which is what lets a prelaunched
    // replacement sit beside the live shim it is about to replace.
    const h = harness({ withoutLockInjection: true });

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(
      response.result.case === "failure" ? response.result.value.cause.case : undefined,
    ).toBe("noSession");
  });
});

describe("the cadence a build that injects no scheduler beats on", () => {
  it("starts and stops a session on the real scheduler", async () => {
    const h = harness({ withoutScheduler: true });
    await started(h);

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(
      response.result.case === "success" ? response.result.value.closed?.how.case : undefined,
    ).toBe("idle");
  });
});

describe("whose book a gated ask lands on", () => {
  /** Raise one ask and let the stand-down resolve it as denied. */
  const askUnder = async (h: Harness, agentID: string): Promise<void> => {
    const spec = h.queries[0]?.spec;
    if (spec === undefined) throw new Error("no query");
    const pending = spec.canUseTool("Bash", {}, {
      signal: new AbortController().signal,
      toolUseID: "toolu_asked",
      agentID,
      requestId: "req_1",
    });
    await Promise.resolve();
    await h.engine.standDown("SIGTERM");
    await pending;
  };

  /** The book the gate's permission frame landed on. */
  const bookOf = (h: Harness): string | undefined => {
    for (const entry of h.persistence.buffered) {
      if (entry.item.kind !== "frame") continue;
      const result = entry.item.frame.result;
      if (result.case !== "update") continue;
      if (result.value.update.case !== "permission") continue;
      return entry.agentId?.value;
    }
    return undefined;
  };

  it("takes the vendor at its word when it names the MAIN agent", async () => {
    const h = harness();
    await started(h);
    const sessionId =
      h.queries[0]?.spec.binding.kind === "fresh" ? h.queries[0].spec.binding.sessionId : "";
    const before = logSinkMark();

    await askUnder(h, mainAgentId(sessionId).value);

    expect(logContextFor(before, "an agent this session never announced")).toBeUndefined();
  });

  it("books an ask under a subagent this session ANNOUNCED, task table or not", async () => {
    // A SYNCHRONOUS subagent runs inside the turn and is never a task, so the
    // live table never holds it -- the announcement is the only record.
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            activityEntry(
              "toolu_spawn",
              {
                case: "subagent",
                value: create(conversationv1.AgentSubagentSchema, {
                  result: {
                    case: "start",
                    value: create(conversationv1.AgentSubagentStartSchema, {
                      createdAgentId: create(conversationv1.AgentIdSchema, { value: "agent-child" }),
                    }),
                  },
                }),
              },
              "subagent_start",
            ),
          ]
        : [];
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-000000000101"));
    h.persistence.buffered.length = 0;

    await askUnder(h, "agent-child");

    expect(bookOf(h)).toBe("agent-child");
  });

  it("flags an ask raised inside a KEEP-ALIVE turn as keep-alive", async () => {
    // A keep-alive turn's rows are recorded and never served, and the gate's
    // own rows are no exception.
    const h = harness();
    await started(h);
    keepaliveNow(h);
    await new Promise((resolve) => setImmediate(resolve));
    // THE ASK FOLLOWS THE ASSISTANT MESSAGE THAT CALLED THE TOOL, and that
    // message is the keep-alive turn's first reply — stamped with its send.
    await h.engine.onSdkMessage(answering(h, assistantMessage("keepalive-tool-call-uuid")));
    h.persistence.buffered.length = 0;

    await askUnder(h, "");

    expect(
      h.persistence.buffered.find((entry) => entry.source.discriminator.includes("permission"))
        ?.keepalive,
    ).toBe(true);
  });
});

describe("what the fold is told about a live task", () => {
  it("answers an empty originating call for a task that named none", async () => {
    // Tracked for liveness, addressable by nobody: absence would read as "no
    // such task", which is a different fact.
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: "t20",
      task_type: "local_bash",
      description: "sleep 600",
      uuid: "00000000-0000-4000-8000-000000000102",
      session_id: "s",
    } as never);

    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-000000000103"));

    expect(h.fold.contexts.at(-1)?.liveTask("t20")).toEqual({ toolUseId: "", taskType: "local_bash" });
  });

  it("names the turn a task started inside", async () => {
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    const before = logSinkMark();

    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: "t21",
      tool_use_id: "toolu_bg",
      task_type: "local_bash",
      description: "sleep 600",
      uuid: "00000000-0000-4000-8000-000000000104",
      session_id: "s",
    } as never);

    expect(logContextFor(before, "recorded a live detached-work item")?.turn_id).toBe("turn-1");
  });
});

describe("the vendor answers the engine maps around an absent field", () => {
  it("leaves an mcp tool the vendor said nothing about UNSTATED, not false", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.contextUsage = {
          ...query.contextUsage,
          mcpTools: [{ name: "search", serverName: "docs", tokens: 9 }],
        };
      },
    });
    const seen = await pushedUpdates(
      h,
      (update) => (update.case === "contextUsage" ? update.value : undefined),
      async () => {
        await started(h);
      },
    );

    expect(seen[0]?.mcpTools[0]?.isLoaded).toBeUndefined();
  });

  it("states an empty error for a failed server the vendor gave no words for", async () => {
    const h = harness({ mcp: [{ name: "docs", status: "failed" }] as McpServerStatusLike[] });
    const seen = await pushedUpdates(
      h,
      (update) => (update.case === "mcpServer" ? update.value.health : undefined),
      async () => {
        await started(h);
      },
    );
    const health = seen[0];

    expect(health?.case === "failed" ? health.value.error : undefined).toBe("");
  });

  it("states NO effort levels for a model that supports effort and lists none", async () => {
    const h = harness({
      onQueryCreated: (query) => {
        query.models = [{ value: "m", displayName: "M", description: "d", supportsEffort: true }];
      },
    });
    const response = await started(h);
    const support =
      response.result.case === "success"
        ? response.result.value.session?.modelCatalog[0]?.capabilities?.effortSupport
        : undefined;

    expect(support?.case === "effortSupported" ? support.value.levels : undefined).toEqual([]);
  });

  it("fans out a fold update whose arm is not set at all", async () => {
    const h = harness();
    const arms = await pushedUpdates(
      h,
      (update) => (update.case === undefined ? "unset" : undefined),
      async () => {
        await started(h);
        h.fold.entriesFor = (message) =>
          message.type === "assistant"
            ? [foldEntry({ kind: "session_update", update: create(conversationv1.SessionUpdateSchema, {}) }, "unset_arm")]
            : [];
        await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-000000000105"));
      },
    );

    expect(arms).toContain("unset");
  });

  it("names no previous id when a reset arrives before the session has one", async () => {
    const h = harness();
    const before = logSinkMark();

    // The fold refuses to key rows before an identity exists, so the message
    // does not survive the call -- but the reset is noted before that point.
    await expect(
      h.engine.onSdkMessage({
        type: "conversation_reset",
        new_conversation_id: "33333333-3333-4333-8333-333333333333",
        uuid: "00000000-0000-4000-8000-000000000106",
        session_id: "s",
      } as never),
    ).rejects.toThrow(/identity is not established/);

    expect(logContextFor(before, "the vendor reset the conversation")?.previous).toBe("");
  });
});

describe("the fold rows the engine walks past", () => {
  it("records a terminal frame without tracking it as a unit in flight", async () => {
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            foldEntry(
              {
                kind: "frame",
                frame: create(conversationv1.AgentFrameSchema, {
                  result: {
                    case: "success",
                    value: create(conversationv1.AgentSuccessSchema, {}),
                  },
                }),
              },
              "agent_success",
            ),
          ]
        : [];

    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-000000000107"));

    expect(h.persistence.buffered.some((entry) => entry.upsertKey === "k-agent_success")).toBe(true);
  });

  it("records a frame update that is neither a permission nor an activity", async () => {
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            foldEntry(
              {
                kind: "frame",
                frame: create(conversationv1.AgentFrameSchema, {
                  result: {
                    case: "update",
                    value: create(conversationv1.AgentUpdateSchema, {
                      update: {
                        case: "contextCut",
                        value: create(conversationv1.ContextCutSchema, {}),
                      },
                    }),
                  },
                }),
              },
              "context_cut",
            ),
          ]
        : [];

    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-000000000108"));

    expect(h.persistence.buffered.some((entry) => entry.upsertKey === "k-context_cut")).toBe(true);
  });

  it("remembers no denial for a fold denial that named no gated call", async () => {
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            foldEntry(
              {
                kind: "frame",
                frame: create(conversationv1.AgentFrameSchema, {
                  result: {
                    case: "update",
                    value: create(conversationv1.AgentUpdateSchema, {
                      update: {
                        case: "permission",
                        value: create(conversationv1.AgentPermissionSchema, {
                          result: {
                            case: "success",
                            value: create(conversationv1.AgentPermissionSuccessSchema, {
                              decision: {
                                case: "denied",
                                value: create(conversationv1.AgentPermissionDeniedSchema, {
                                  by: {
                                    case: "policy",
                                    value: create(
                                      conversationv1.AgentPermissionDeniedByPolicySchema,
                                      {},
                                    ),
                                  },
                                }),
                              },
                            }),
                          },
                        }),
                      },
                    }),
                  },
                }),
              },
              "permission_denied_unnamed",
            ),
          ]
        : [];

    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-000000000109"));
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-00000000010a"));

    // The empty handle addresses nothing, and inventing one would make the
    // next tool_result read as a relayed deny of a call that never happened.
    expect(h.fold.contexts.at(-1)?.deniedCall("")).toBe(false);
  });

  it("ANNOUNCES nothing for a spawn that named no created agent", async () => {
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            activityEntry(
              "toolu_spawn",
              {
                case: "subagent",
                value: create(conversationv1.AgentSubagentSchema, {
                  result: {
                    case: "start",
                    value: create(conversationv1.AgentSubagentStartSchema, {}),
                  },
                }),
              },
              "subagent_start_unnamed",
            ),
          ]
        : [];
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-00000000010b"));

    const iterator = h.engine
      .watchAgent(
        create(shimv1.WatchAgentRequestSchema, {
          target: create(conversationv1.AgentIdSchema, { value: "agent-child" }),
        }),
      )[Symbol.asyncIterator]();

    await expect(iterator.next()).rejects.toThrow(/no agent by that id/);
  });

  it("an activity naming no unit leaves nothing to detach: a detach naming none is invalid input", async () => {
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            foldEntry(
              {
                kind: "frame",
                frame: create(conversationv1.AgentFrameSchema, {
                  result: {
                    case: "update",
                    value: create(conversationv1.AgentUpdateSchema, {
                      update: {
                        case: "activity",
                        value: create(conversationv1.AgentActivitySchema, {
                          item: {
                            case: "bash",
                            value: create(conversationv1.AgentBashSchema, {
                              result: {
                                case: "start",
                                value: create(conversationv1.AgentBashStartSchema, {}),
                              },
                            }),
                          },
                        }),
                      },
                    }),
                  },
                }),
              },
              "unnamed_activity",
            ),
          ]
        : [];
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-00000000010c"));

    // An empty unit is invalid input, refused before the vendor is asked (the
    // table's own refusal to track "" is foreground.test.ts's subject).
    const refused = h.engine.detachForeground(
      create(shimv1.DetachForegroundRequestSchema, {
        unit: create(conversationv1.AgentActivityIdSchema, {}),
      }),
    );

    await expect(refused).rejects.toMatchObject({ code: Code.InvalidArgument });
    expect(h.queries[0]?.query.calls.filter((call) => call.startsWith("backgroundTasks"))).toEqual([]);
  });

  it("settles an activity that names a unit but no kind", async () => {
    const h = harness();
    await started(h);
    h.fold.entriesFor = (message) =>
      message.type === "assistant"
        ? [
            foldEntry(
              {
                kind: "frame",
                frame: create(conversationv1.AgentFrameSchema, {
                  result: {
                    case: "update",
                    value: create(conversationv1.AgentUpdateSchema, {
                      update: {
                        case: "activity",
                        value: create(conversationv1.AgentActivitySchema, {
                          activityId: create(conversationv1.AgentActivityIdSchema, {
                            value: "toolu_kindless",
                          }),
                        }),
                      },
                    }),
                  },
                }),
              },
              "kindless_activity",
            ),
          ]
        : [];
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-00000000010d"));

    const response = await h.engine.detachForeground(
      create(shimv1.DetachForegroundRequestSchema, {
        unit: create(conversationv1.AgentActivityIdSchema, { value: "toolu_kindless" }),
      }),
    );

    expect(
      response.result.case === "failure" ? response.result.value.kind.case : undefined,
    ).toBe("alreadyConcluded");
  });
});

describe("a DetachForeground reaches the fold as the user's request", () => {
  const detachUnit = (unit: string): shimv1.DetachForegroundRequest =>
    create(shimv1.DetachForegroundRequestSchema, {
      unit: create(conversationv1.AgentActivityIdSchema, { value: unit }),
    });

  it("notes the unit with the fold when the vendor moved it", async () => {
    // Arrange
    const h = harness({ backgroundTasks: true });
    await started(h);

    // Act
    await h.engine.detachForeground(detachUnit("toolu_moved"));

    // Assert
    expect([h.fold.userDetaches, h.fold.retiredUserDetaches]).toEqual([["toolu_moved"], []]);
  });

  it("retires the unit with the fold when the vendor moved nothing", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    await h.engine.detachForeground(detachUnit("toolu_unmoved"));

    // Assert
    expect(h.fold.retiredUserDetaches).toEqual([
      { toolUseId: "toolu_unmoved", why: "the vendor moved nothing for the request" },
    ]);
  });
});

describe("the session's own beats once the vendor query is gone", () => {
  /** Bring a session up and then lose its query the way a broken stream does. */
  const withDeadQuery = async (): Promise<Harness> => {
    const h = harness();
    await started(h);
    h.queries[0]?.query.emit(assistantMessage("00000000-0000-4000-8000-00000000010e"));
    h.queries[0]?.query.fail(new Error("the vendor stream broke"));
    for (let attempt = 0; attempt < 50; attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
    h.persistence.buffered.length = 0;
    return h;
  };

  it("submits no keep-alive prompt once there is nothing to submit to", async () => {
    const h = await withDeadQuery();

    h.scheduler.fireTimeout();
    await new Promise((resolve) => setImmediate(resolve));

    expect(h.persistence.buffered.filter((entry) => entry.item.kind === "prompt")).toEqual([]);
  });

  it("accepts a model change without asking a vendor that is gone", async () => {
    const h = await withDeadQuery();
    const before = h.queries[0]?.query.calls.filter((call) => call.startsWith("setModel")).length ?? 0;
    await h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-haiku-4-5" }),
      }),
    );

    expect(h.queries[0]?.query.calls.filter((call) => call.startsWith("setModel")).length).toBe(before);
  });
});

describe("the record a dead vendor leaves", () => {
  /**
   * Bring a session up, let its child say something and end, then break the
   * stream — the order a real death arrives in.
   */
  async function died(options: { said: string; code: number | null; signal: string | null }): Promise<void> {
    const h = harness();
    await started(h);
    const child = h.queries[0];
    child?.spec.onStderr?.(options.said);
    child?.spec.onChildExit?.({ code: options.code, signal: options.signal });
    child?.query.fail(new Error("ProcessTransport is not ready for writing"));
    for (let attempt = 0; attempt < 50; attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
  }

  it("names the cause the stream reported", async () => {
    const before = logSinkMark();

    await died({ said: "", code: 1, signal: null });

    expect(logContextFor(before, "the vendor query is gone")?.cause).toBe(
      "ProcessTransport is not ready for writing",
    );
  });

  it("carries the child's exit code", async () => {
    // THE FACT THAT WAS MISSING. A vendor died on 2026-09-14 and the immediate
    // cause could not be recovered from any log afterwards.
    const before = logSinkMark();

    await died({ said: "", code: 137, signal: null });

    expect(logContextFor(before, "the vendor query is gone")?.vendor_exit_code).toBe(137);
  });

  it("carries the signal that killed the child", async () => {
    const before = logSinkMark();

    await died({ said: "", code: null, signal: "SIGKILL" });

    expect(logContextFor(before, "the vendor query is gone")?.vendor_exit_signal).toBe("SIGKILL");
  });

  it("carries the last words the child wrote to stderr", async () => {
    const before = logSinkMark();

    await died({ said: "out of memory\n", code: 137, signal: null });

    expect(logContextFor(before, "the vendor query is gone")?.vendor_stderr).toBe("out of memory");
  });

  it("distinguishes a child that never ended from one that exited zero", async () => {
    // -1 AND NOT AN OMITTED FIELD. A field that disappears makes "the child
    // exited 0" and "no child ever ended" the same record, and those are
    // opposite diagnoses.
    const h = harness();
    await started(h);
    const before = logSinkMark();
    h.queries[0]?.query.fail(new Error("the vendor stream broke"));
    for (let attempt = 0; attempt < 50; attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }

    expect(logContextFor(before, "the vendor query is gone")?.vendor_exit_code).toBe(-1);
  });

  it("records the death at ERROR", async () => {
    const before = logSinkMark();

    await died({ said: "", code: 1, signal: null });

    expect(logLevelFor(before, "the vendor query is gone")).toBe("error");
  });
});

describe("SetSessionModel's remaining arms", () => {
  it("throws when it reaches the engine with no model at all", async () => {
    const h = harness();
    await started(h);

    await expect(
      h.engine.setSessionModel(create(shimv1.SetSessionModelRequestSchema, {})),
    ).rejects.toThrow(/no model/);
  });

  it("tells the first caller when a later change replaced it mid-turn", async () => {
    // Leaving the first caller holding a promise nothing will settle is worse
    // than telling it the change did not land.
    const h = harness();
    await started(h);
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    const first = h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-haiku-4-5" }),
      }),
    );
    await Promise.resolve();
    const second = h.engine.setSessionModel(
      create(shimv1.SetSessionModelRequestSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-sonnet-5" }),
      }),
    );
    h.queries[0]?.query.emit(resultMessage("dddddddd-dddd-4ddd-8ddd-dddddddddddd"));
    const response = await first;
    await second;

    expect(
      response.result.case === "failure" ? response.result.value.detail : undefined,
    ).toBe("a later SetSessionModel replaced this one before the turn ended");
  });
});

describe("KillSession refused over live work alone", () => {
  it("says there is NO turn in flight when only detached work is live", async () => {
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: "t30",
      tool_use_id: "toolu_live",
      task_type: "local_bash",
      description: "sleep 600",
      uuid: "00000000-0000-4000-8000-00000000010f",
      session_id: "s",
    } as never);

    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    expect(
      response.result.case === "failure" ? response.result.value.detail : undefined,
    ).toBe("the session has no turn in flight and 1 live item(s)");
  });
});

describe("the cold gate's compact remediation, in detail", () => {
  /** A cold resume, remediated by compaction under `remediation`. */
  const compactWith = (
    h: Harness,
    remediation: conversationv1.SessionColdRemediation,
  ): Promise<shimv1.StartSessionResponse> => {
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    return startCompacted(h, resumeRequest("resume-1", remediation));
  };

  it("summarizes on the model the remediation named", async () => {
    const h = harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      onInferenceCreated: (query, _spec, index) => {
        if (index === 0) emitSummary(query, "eeeeeeee-eeee-4eee-8eee-eeeeeeeeeeee");
      },
    });
    const pending = compactWith(
      h,
      create(conversationv1.SessionColdRemediationSchema, {
        remediation: {
          case: "compact",
          value: create(conversationv1.SessionColdCompactSchema, {
            scope: conversationv1.SessionCompactScope.ALL,
            model: create(conversationv1.AgentModelSchema, { name: "claude-haiku-4-5" }),
          }),
        },
      }),
    );
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    expect(h.inferences[0]?.spec.model).toBe("claude-haiku-4-5");
  });

  it("ignores everything the summarizing session says before its result", async () => {
    const h = harness({
      nowMs: 1_000_000 + 10 * 60 * 1000,
      onInferenceCreated: (query, _spec, index) => {
        if (index !== 0) return;
        query.emit(initMessage());
        query.emit(assistantMessage("00000000-0000-4000-8000-000000000110"));
        query.emit(resultMessage("ffffffff-ffff-4fff-8fff-ffffffffffff"));
      },
    });
    const pending = compactWith(
      h,
      create(conversationv1.SessionColdRemediationSchema, {
        remediation: {
          case: "compact",
          value: create(conversationv1.SessionColdCompactSchema, {
            scope: conversationv1.SessionCompactScope.ALL,
          }),
        },
      }),
    );
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));

    expect((await pending).result.case).toBe("success");
  });
});

describe("reconciliation's remaining descriptions", () => {
  it("re-adopts a live shell whose row holds no arm, announcing it with an empty command", async () => {
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("b02")],
    });
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries: [
        create(conversationv1.HistoryEntryAtSchema, {
          at: create(conversationv1.HistoryPointerSchema, { value: "1" }),
          entry: create(conversationv1.HistoryEntrySchema, {
            entry: {
              case: "agentFrame",
              value: create(conversationv1.AgentFrameSchema, {
                result: {
                  case: "update",
                  value: create(conversationv1.AgentUpdateSchema, {
                    update: {
                      case: "activity",
                      value: create(conversationv1.AgentActivitySchema, {
                        activityId: create(conversationv1.AgentActivityIdSchema, { value: "b02" }),
                        item: {
                          case: "bash",
                          value: create(conversationv1.AgentBashSchema, {}),
                        },
                      }),
                    },
                  }),
                },
              }),
            },
          }),
        }),
      ],
      boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
    });

    const response = await started(h);

    const live = response.result.case === "success" ? (response.result.value.session?.liveWork ?? []) : [];
    const origin = live[0]?.origin;
    const work = origin?.case === "created" ? origin.value.workCreated?.work : undefined;
    expect(work?.case === "bash" && work.value.result.case === "start" ? work.value.result.value.command?.line : undefined).toBe("");
  });

  it("does not close the MAIN agent's own book when the store lists it as live", async () => {
    const h = harness();
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveAgents: [mainAgentId("resume-1")],
    });
    writeTranscript(h.configDir, h.cwd, "resume-1", [assistantLine()]);
    const pending = h.engine.startSession(resumeRequest("resume-1"));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
    await pending;

    expect(
      h.persistence.buffered.some((entry) => entry.agentId?.value === mainAgentId("resume-1").value
        && entry.source.discriminator.includes("swept_up")),
    ).toBe(false);
  });
});

describe("a WatchBash stream that ends on its own", () => {
  it("leaves the teardown nothing to wait for", async () => {
    const h = harness({ watcherConclusionBudgetMs: 25 });
    await started(h);
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: "t40",
      tool_use_id: "toolu_watched",
      task_type: "local_bash",
      description: "sleep 600",
      uuid: "00000000-0000-4000-8000-000000000111",
      session_id: "s",
    } as never);
    for await (const _frame of h.engine.watchBash(
      create(shimv1.WatchBashRequestSchema, {
        work: create(conversationv1.DetachedWorkIdSchema, { value: "toolu_watched" }),
      }),
    )) {
      // drained to completion, which is what disposes the watcher
    }
    const before = logSinkMark();

    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    expect(logContextFor(before, "did not end within its conclusion budget")).toBeUndefined();
  });
});

describe("a turn that ends while the session is standing down", () => {
  it("does NOT re-probe the vendor it is about to close", async () => {
    // The stand-down is already tearing the query down; a probe raced against
    // it can only answer for a session that no longer exists.
    let releaseInterrupt = (): void => undefined;
    const interrupted = new Promise<void>((resolve) => {
      releaseInterrupt = resolve;
    });
    const h = harness({
      onQueryCreated: (query) => {
        query.interrupt = async () => {
          query.calls.push("interrupt");
          await interrupted;
          return { still_queued: [] };
        };
      },
    });
    await started(h);
    keepaliveNow(h);
    await new Promise((resolve) => setImmediate(resolve));
    const standing = h.engine.standDown("SIGTERM");
    for (let attempt = 0; attempt < 20 && !(h.queries[0]?.query.calls.includes("interrupt") ?? false); attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
    const before = h.queries[0]?.query.calls.filter((call) => call === "mcpServerStatus").length ?? 0;

    await h.engine.onSdkMessage(resultMessage("11111111-2222-4333-8444-555555555555"));
    releaseInterrupt();
    await standing;

    expect(h.queries[0]?.query.calls.filter((call) => call === "mcpServerStatus").length).toBe(before);
  });
});

/**
 * StartSession finishing after the vendor query died under it.
 *
 * The opening probes and the reconciliation run AFTER the query is up, and
 * nothing makes the vendor survive them: a query that dies while the catalog
 * call is outstanding leaves the rest of StartSession with no vendor to ask.
 * Each remaining step has to answer for a session with no query rather than
 * raise on one.
 */
describe("StartSession's remaining steps when the query died under them", () => {
  /**
   * Start a session, lose the query while `supportedModels` is outstanding,
   * then let StartSession run the rest of its opening.
   */
  async function startedWithQueryLostMidOpening(): Promise<Harness> {
    let release = (): void => undefined;
    const catalog = new Promise<void>((resolve) => {
      release = resolve;
    });
    const h = harness({
      onQueryCreated: (query) => {
        query.supportedModels = async (): Promise<ModelInfoLike[]> => {
          query.calls.push("supportedModels");
          await catalog;
          return [];
        };
      },
    });
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("b01")],
    });
    const pending = h.engine.startSession(freshRequest());
    const first = await untilQuery(h, 0);
    const sessionId = first.spec.binding.kind === "fresh" ? first.spec.binding.sessionId : "";
    first.query.emit(initMessage({ sessionId }));
    for (let attempt = 0; attempt < 50 && !first.query.calls.includes("supportedModels"); attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
    // The loop is PARKED in the iterator, so a message unparks it and the
    // failure is raised on the next pull, exactly as a real iterator throws.
    first.query.emit(assistantMessage("00000000-0000-4000-8000-000000000120"));
    first.query.fail(new Error("the vendor stream broke"));
    for (let attempt = 0; attempt < 50 && h.engine.pushes.faultCount === 0; attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
    release();
    await pending;
    return h;
  }

  it("probes no mcp server health without a vendor to probe", async () => {
    const h = await startedWithQueryLostMidOpening();

    expect(h.queries[0]?.query.calls).not.toContain("mcpServerStatus");
  });

  it("asks no context usage without a vendor to ask", async () => {
    const h = await startedWithQueryLostMidOpening();

    expect(h.queries[0]?.query.calls).not.toContain("getContextUsage");
  });

  it("writes no terminal for live work the record states no kind for, even with the query gone", async () => {
    // Survival is never the vendor's to answer: a shell's spool may still be
    // growing whether or not any query is alive, so only its sidecar ends it.
    const h = await startedWithQueryLostMidOpening();

    expect(h.persistence.buffered.some((entry) => entry.upsertKey === "bash:b01:terminal")).toBe(false);
  });
});

/**
 * The shim's own durable log dying.
 *
 * IT OWNS ITS OWN LOGGER. The shim's log sink is ONE process-wide singleton
 * and a poisoning is one-way -- a poisoned sink drops every later record --
 * so poisoning the one this file shares would decide the verdict of every
 * test that reads a log line, depending only on which ran first. Instead the
 * scenario takes a FRESH module graph: its own `log.ts`, its own `node:fs`
 * mock, and the `createEngine` bound to them, so the listener that must hear
 * the poisoning is registered on the sink that was poisoned. The file's own
 * logger is never touched, and this describe may run in any position.
 */
describe("the durable log sink being poisoned", () => {
  it("states the loss on WatchSession, the only channel left once fd 3 is gone", () => {
    // Arrange: the engine hears poisonings through a subscription of this
    // test's own, never the process-wide sink, whose poisoning is one-way and
    // would decide every later test that reads a log line (log.test.ts pins
    // that a poisoning reaches the sink's subscribers).
    let poison: (cause: Error) => void = () => undefined;
    const h = harness({
      onLogSinkPoisoned: (listener) => {
        poison = listener;
        return () => undefined;
      },
    });

    // Act
    poison(new Error("fd 3 is gone"));

    // Assert
    expect(h.engine.pushes.faultCount).toBeGreaterThan(0);
  });
});

/**
 * A TRANSIENT FAULT LIFTS WHEN THE SAME OPERATION SUCCEEDS.
 *
 * WHAT THIS GUARDS, and why it exists: a single `SQLITE_BUSY` on one store read
 * made the owner's shim unhealthy for twenty-two hours. Every new WatchSession
 * was answered with that one fault still standing, so the daemon refused to
 * adopt the shim on every boot, forever. A transient condition that raises a
 * permanent verdict is the defect — so every fault-raising operation here has
 * its own component, and every transient one clears its component when it next
 * succeeds.
 */
describe("a component that recovers", () => {
  /** The faults standing right now, by component. */
  function standingFaults(h: Harness): { component: string; detail: string }[] {
    const update = h.engine.pushes.diagnostics().update;
    if (update.case !== "diagnostics") throw new Error("diagnostics is the only arm here");
    const health = update.value.health;
    if (health.case !== "unhealthy") return [];
    return health.value.faults.map((fault) => ({
      component: fault.component,
      detail: fault.detail,
    }));
  }

  /** The components with a fault standing right now. */
  function faultyComponents(h: Harness): string[] {
    return standingFaults(h).map((fault) => fault.component);
  }

  /** Drive one prompt to its `result`, which is what re-probes the pulled facts. */
  async function closeATurn(h: Harness, turn: string): Promise<void> {
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: turn }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    h.queries[0]?.query.emit(resultMessage());
  }

  it("clears the record plane's fault when its degraded window closes", async () => {
    // Arrange: the store stopped answering the writer, then answered again.
    const h = harness();
    await started(h);
    h.persistence.raiseDegradedWindow("the store stopped answering");
    h.persistence.raiseFault("the store stopped answering");
    expect(faultyComponents(h)).toContain("store-writer");

    // Act.
    h.persistence.closeDegradedWindow("the store stopped answering", 3);

    // Assert.
    expect(faultyComponents(h)).toEqual([]);
  });

  // ONE OUTAGE IS ONE WINDOW. The writer announces its window twice, and
  // relaying both as fresh windows left a consumer reading two holes where
  // there was one.
  it("closes the window it already holds instead of recording a second one", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    h.persistence.raiseDegradedWindow("the store stopped answering");

    // Act.
    h.persistence.closeDegradedWindow("the store stopped answering", 3);

    // Assert.
    const update = h.engine.pushes.diagnostics().update;
    if (update.case !== "diagnostics") throw new Error("diagnostics is the only arm here");
    const windows = update.value.degradedWindows.filter(
      (window) => window.component === "store-writer",
    );
    expect(windows.map((window) => window.extent.case)).toEqual(["closed"]);
  });

  // A CLOSED WINDOW WITH NOTHING TO CLOSE IS STILL A FACT. If the open
  // announcement never reached this session -- a watch that attached after it,
  // or a plane that only ever announced the closing -- the hole still happened
  // and a consumer is still entitled to it.
  it("records a closing window that matches nothing standing", async () => {
    // Arrange.
    const h = harness();
    await started(h);

    // Act.
    h.persistence.closeDegradedWindow("a hole this session never saw open", 2);

    // Assert.
    const update = h.engine.pushes.diagnostics().update;
    if (update.case !== "diagnostics") throw new Error("diagnostics is the only arm here");
    expect(
      update.value.degradedWindows.map((window) => [window.reason, window.extent.case]),
    ).toEqual([["a hole this session never saw open", "closed"]]);
  });

  it("clears the context-usage probe's fault when the next sample answers", async () => {
    // Arrange: the vendor refuses the first probe only.
    let probes = 0;
    const h = harness({
      onQueryCreated: (query) => {
        query.getContextUsage = async (): Promise<ContextUsageLike> => {
          probes += 1;
          if (probes === 1) throw new Error("the vendor is busy");
          return query.contextUsage;
        };
      },
    });
    await started(h);
    expect(faultyComponents(h)).toContain("vendor-context-usage");

    // Act.
    await closeATurn(h, "turn-1");

    // Assert.
    await untilPushed(h.engine.pushes, "expect(faultyComponents(h)).not.toContain('vendor-context-usage');", () =>
      holds(() => {
        expect(faultyComponents(h)).not.toContain("vendor-context-usage");
      }),
    );
  });

  it("raises the plan-usage read's fault when the vendor refuses it, and clears it when the next read answers", async () => {
    // Arrange: the vendor refuses the first read only.
    let reads = 0;
    const h = harness({
      onQueryCreated: (query) => {
        query.usage_EXPERIMENTAL_MAY_CHANGE_DO_NOT_RELY_ON_THIS_API_YET = async (): Promise<PlanUsageLike> => {
          reads += 1;
          if (reads === 1) throw new Error("the usage endpoint is busy");
          return { subscription_type: null, rate_limits_available: false, rate_limits: null };
        };
      },
    });
    await started(h);
    await untilPushed(h.engine.pushes, "the plan usage's fault to stand", () =>
      holds(() =>
        expect(standingFaults(h)).toContainEqual({
          component: "vendor-plan-usage",
          detail: "usage_EXPERIMENTAL_MAY_CHANGE_DO_NOT_RELY_ON_THIS_API_YET failed: the usage endpoint is busy",
        }),
      ),
    );

    // Act.
    await closeATurn(h, "turn-1");

    // Assert.
    await untilPushed(h.engine.pushes, "the plan usage's fault to clear", () =>
      holds(() => expect(faultyComponents(h)).not.toContain("vendor-plan-usage")),
    );
  });

  it("clears the mcp probe's fault when the next probe answers", async () => {
    // Arrange.
    let probes = 0;
    const h = harness({
      onQueryCreated: (query) => {
        query.mcpServerStatus = async (): Promise<McpServerStatusLike[]> => {
          probes += 1;
          if (probes === 1) throw new Error("the vendor is busy");
          return query.mcp;
        };
      },
    });
    await started(h);
    expect(faultyComponents(h)).toContain("vendor-mcp-status");

    // Act.
    await closeATurn(h, "turn-1");

    // Assert.
    await untilPushed(h.engine.pushes, "expect(faultyComponents(h)).not.toContain('vendor-mcp-status');", () =>
      holds(() => {
        expect(faultyComponents(h)).not.toContain("vendor-mcp-status");
      }),
    );
  });

  it("clears the model catalog's fault when the next read answers", async () => {
    // Arrange.
    // The FIRST read is the start's own live signal, which has to answer or
    // there is no session to fault; the fault under test is the read after it.
    let reads = 0;
    const h = harness({
      onQueryCreated: (query) => {
        query.supportedModels = async (): Promise<ModelInfoLike[]> => {
          reads += 1;
          if (reads === 2) throw new Error("the vendor is busy");
          return query.models;
        };
      },
    });
    await started(h);
    await closeATurn(h, "turn-1");
    await untilPushed(h.engine.pushes, "expect(faultyComponents(h)).toContain('vendor-model-catalog');", () =>
      holds(() => {
        expect(faultyComponents(h)).toContain("vendor-model-catalog");
      }),
    );

    // Act.
    await closeATurn(h, "turn-2");

    // Assert.
    await untilPushed(h.engine.pushes, "expect(faultyComponents(h)).not.toContain('vendor-model-catalog');", () =>
      holds(() => {
        expect(faultyComponents(h)).not.toContain("vendor-model-catalog");
      }),
    );
  });

  // THE OWNER'S OWN FAULT, EXACTLY. The re-announcement's read of the open
  // obligations met a locked database once and the verdict never lifted.
  it("clears the open-obligations fault when a later read answers", async () => {
    // Arrange: StartSession's own reconciliation met a locked database.
    const h = harness();
    h.persistence.liveWorkError = new PersistenceError(
      "store_unavailable",
      "storage failure: begin read transaction: database is locked (5) (SQLITE_BUSY)",
    );
    await started(h);
    expect(faultyComponents(h)).toContain("store-live-work");

    // Act: the store answers, and a new WatchSession re-announces from it.
    h.persistence.liveWorkError = undefined;
    const stream = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}));
    const watch = stream[Symbol.asyncIterator]();
    await watch.next();
    await watch.next();

    // Assert.
    await untilPushed(h.engine.pushes, "expect(faultyComponents(h)).not.toContain('store-live-work');", () =>
      holds(() => {
        expect(faultyComponents(h)).not.toContain("store-live-work");
      }),
    );
    await watch.return?.();
  });

  it("clears the keep-alive's fault when the next beat submits", async () => {
    // Arrange: the first beat cannot record its prompt.
    const h = harness();
    await started(h);
    h.persistence.writeThrows = new Error("the row could not be enveloped");
    keepaliveNow(h);
    await untilPushed(h.engine.pushes, "expect(faultyComponents(h)).toContain('shim-engine-keepalive');", () =>
      holds(() => {
        expect(faultyComponents(h)).toContain("shim-engine-keepalive");
      }),
    );

    // Act.
    h.persistence.writeThrows = undefined;
    keepaliveNow(h);

    // Assert.
    await untilPushed(h.engine.pushes, "expect(faultyComponents(h)).not.toContain('shim-engine-keepalive');", () =>
      holds(() => {
        expect(faultyComponents(h)).not.toContain("shim-engine-keepalive");
      }),
    );
  });

  // THE ONE FAULT MEANT TO STAND. Nothing in this process restarts a query it
  // lost, and the per-operation components are what keep a probe that still
  // answers from clearing it.
  it("keeps the lost query's fault standing while another component recovers", async () => {
    // Arrange: the context probe refuses once, and then the query dies.
    let probes = 0;
    const h = harness({
      onQueryCreated: (query) => {
        query.getContextUsage = async (): Promise<ContextUsageLike> => {
          probes += 1;
          if (probes === 1) throw new Error("the vendor is busy");
          return query.contextUsage;
        };
      },
    });
    await started(h);
    h.queries[0]?.query.fail(new Error("the vendor process is gone"));
    await untilPushed(h.engine.pushes, "expect(faultyComponents(h)).toContain('vendor-query');", () =>
      holds(() => {
        expect(faultyComponents(h)).toContain("vendor-query");
      }),
    );

    // Act: the context probe is resolved directly, the way a later sample does.
    h.engine.pushes.resolveComponent("vendor-context-usage", 0);

    // Assert.
    expect(faultyComponents(h)).toEqual(["vendor-query"]);
  });
});

/**
 * LIVE WORK NO ROW OF THE MAIN BOOK DESCRIBES.
 *
 * `GetLiveWork` is scoped to this session's lineage, so such a handle IS this
 * conversation's work, and its absence from the announcement is a record-plane
 * loss: stated at ERROR, never judged by asking the vendor (`backgroundTasks`
 * MOVES foreground work, and answers `false` for work already in the
 * background, so it is no observation).
 */
describe("re-announcing live work the record cannot describe", () => {
  /** A session whose store holds one live handle with no row in this book. */
  async function sessionWithForeignHandle(): Promise<Harness> {
    const h = harness();
    await started(h);
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("toolu_foreign")],
    });
    await vendorRunsLive(h, "toolu_foreign", "local_agent");
    return h;
  }

  /** Open one WatchSession far enough to take its re-announcement. */
  async function reannounce(h: Harness): Promise<void> {
    const stream = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}));
    const watch = stream[Symbol.asyncIterator]();
    await watch.next();
    await watch.next();
    await watch.return?.();
  }

  it("records the undescribable handle at ERROR", async () => {
    // Arrange.
    const h = await sessionWithForeignHandle();
    const before = logSinkMark();

    // Act.
    await reannounce(h);

    // Assert.
    const message = "live work of this session has no describable record, so its kind is unknown and it cannot be announced";
    expect([logLevelFor(before, message), logContextFor(before, message)?.work_id]).toEqual(["error", "toolu_foreign"]);
  });

  it("never asks the vendor about it", async () => {
    // Arrange.
    const h = await sessionWithForeignHandle();

    // Act.
    await reannounce(h);

    // Assert.
    expect(h.queries[0]?.query.calls.filter((call) => call.startsWith("backgroundTasks"))).toEqual([]);
  });

  it("announces nothing for a handle it cannot describe", async () => {
    // Arrange.
    const h = await sessionWithForeignHandle();

    // Act.
    const stream = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}));
    const watch = stream[Symbol.asyncIterator]();
    await watch.next();
    const second = await watch.next();
    await watch.return?.();

    // Assert.
    const response = second.value as shimv1.WatchSessionResponse | undefined;
    const frame = response?.frame;
    expect(frame?.case === "sessionStarted" ? frame.value.liveWork : undefined).toEqual([]);
  });
});

/**
 * THE 2026-09-30 ADOPTION: a deploy handed the workspace to a new daemon, which
 * adopted the running shim, and the re-announced `live_work` was EMPTY while
 * the store held two live background subagents. Each unit's row had moved past
 * its start (a background unit's call returns at once, and its beats restate
 * the row), and only a row still at `start` was described.
 */
describe("re-announcing live background work whose row moved past its start", () => {
  /** One unit row of the main book, keyed `id`, holding `item`. */
  function unitRow(id: string, item: conversationv1.AgentActivity["item"]): conversationv1.HistoryEntryAt {
    return create(conversationv1.HistoryEntryAtSchema, {
      at: create(conversationv1.HistoryPointerSchema, { value: id }),
      place: { case: "recordedPlace", value: create(conversationv1.ConversationPlaceSchema, { atMs: 1_000n }) },
      entry: create(conversationv1.HistoryEntrySchema, {
        entry: {
          case: "agentFrame",
          value: create(conversationv1.AgentFrameSchema, {
            result: {
              case: "update",
              value: create(conversationv1.AgentUpdateSchema, {
                update: {
                  case: "activity",
                  value: create(conversationv1.AgentActivitySchema, {
                    activityId: create(conversationv1.AgentActivityIdSchema, { value: id }),
                    item,
                  }),
                },
              }),
            },
          }),
        },
      }),
    });
  }

  /** A started session whose store holds `id` live and whose book holds `row`. */
  async function adoptedWith(
    id: string,
    row: conversationv1.HistoryEntryAt,
    taskType = "local_bash",
  ): Promise<Harness> {
    const h = harness();
    await started(h);
    await vendorRunsLive(h, id, taskType);
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession(id)],
    });
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries: [row],
      boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
    });
    return h;
  }

  /** The `live_work` an adopting daemon's WatchSession is told. */
  async function reannounced(h: Harness): Promise<conversationv1.AgentDetachedWork[]> {
    const stream = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}));
    const watch = stream[Symbol.asyncIterator]();
    await watch.next();
    const second = await watch.next();
    await watch.return?.();
    const frame = (second.value as shimv1.WatchSessionResponse | undefined)?.frame;
    return frame?.case === "sessionStarted" ? frame.value.liveWork : [];
  }

  const BACKGROUND_AGENT = unitRow("toolu_01G8D89ityjVCxRTfqUFCzPR", {
    case: "subagent",
    value: create(conversationv1.AgentSubagentSchema, {
      result: {
        case: "update",
        value: create(conversationv1.AgentSubagentUpdateSchema, {
          prompt: create(conversationv1.AgentSubagentPromptSchema, { text: "audit the footer" }),
        }),
      },
    }),
  });

  const BACKGROUND_SHELL = unitRow("toolu_bg_shell", {
    case: "bash",
    value: create(conversationv1.AgentBashSchema, {
      result: { case: "progress", value: create(conversationv1.AgentToolCallProgressSchema, { lastProgressAtMs: 2_000n }) },
    }),
  });

  const SHELL_START = create(conversationv1.AgentBashSchema, {
    result: {
      case: "start",
      value: create(conversationv1.AgentBashStartSchema, {
        command: create(conversationv1.AgentBashCommandSchema, { line: "npm run test:integration" }),
      }),
    },
  });

  it("re-announces a live background agent whose row carries its launch-time beat", async () => {
    // Arrange.
    const h = await adoptedWith("toolu_01G8D89ityjVCxRTfqUFCzPR", BACKGROUND_AGENT, "local_agent");

    // Act.
    const live = await reannounced(h);

    // Assert.
    expect(live.map((work) => [work.work?.value, work.kind?.kind.case === "subagent" ? work.kind.kind.value.agentId?.value : ""])).toEqual([
      ["toolu_01G8D89ityjVCxRTfqUFCzPR", "toolu_01G8D89ityjVCxRTfqUFCzPR"],
    ]);
  });

  it("re-announces a shell its own table holds running when the store's live set omits it", async () => {
    // Arrange: the store holds the shell's row but not as open live work
    // (2026-10-14: the re-announcement named no shell while the stand-down
    // refusal counted one).
    const h = await adoptedWith("toolu_bg_shell", BACKGROUND_SHELL);
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, { liveDetachedRuns: [] });
    h.persistence.bashFrames = [SHELL_START];

    // Act.
    const live = await reannounced(h);

    // Assert.
    expect(live.map((work) => work.work?.value)).toEqual(["toolu_bg_shell"]);
  });

  it("re-announces a live background shell described from its run's own start row", async () => {
    // Arrange.
    const h = await adoptedWith("toolu_bg_shell", BACKGROUND_SHELL);
    h.persistence.bashFrames = [SHELL_START];

    // Act.
    const live = await reannounced(h);

    // Assert.
    const origin = live[0]?.origin;
    const work = origin?.case === "created" ? origin.value.workCreated?.work : undefined;
    expect(work?.case === "bash" && work.value.result.case === "start" ? work.value.result.value.command?.line : undefined).toBe(
      "npm run test:integration",
    );
  });

  it("reads the shell's start row without waiting for a first row", async () => {
    // Arrange.
    const h = await adoptedWith("toolu_bg_shell", BACKGROUND_SHELL);
    h.persistence.bashFrames = [SHELL_START];

    // Act.
    await reannounced(h);

    // Assert.
    expect([h.persistence.bashRunCalls, h.persistence.bashRunAwaits]).toEqual([["open:toolu_bg_shell"], [false]]);
  });

  it("still re-announces the shell when its start row cannot be read, recording the failure at ERROR", async () => {
    // Arrange.
    const h = await adoptedWith("toolu_bg_shell", BACKGROUND_SHELL);
    h.persistence.openBashRun = () => Promise.reject(new Error("the store is restarting"));
    const before = logSinkMark();

    // Act.
    const live = await reannounced(h);

    // Assert.
    const message = "the live shell run's own start row could not be read; its announcement states no command";
    expect([live.map((work) => work.kind?.kind.case), logLevelFor(before, message), logContextFor(before, message)?.cause]).toEqual([
      ["bash"],
      "error",
      "the store is restarting",
    ]);
  });

  it("states a shell whose store holds no rows at debug, and announces it by handle and kind", async () => {
    // Arrange.
    const h = await adoptedWith("toolu_bg_shell", BACKGROUND_SHELL);
    h.persistence.openBashRun = () => Promise.reject(new PersistenceError("unknown_work", "no rows"));
    const before = logSinkMark();

    // Act.
    const live = await reannounced(h);

    // Assert.
    const message = "the store holds no rows for this live shell run; its announcement states no command";
    expect([live.map((work) => work.kind?.kind.case), logLevelFor(before, message)]).toEqual([["bash"], "debug"]);
  });

  it("never asks the vendor while re-announcing", async () => {
    // Arrange.
    const h = await adoptedWith("toolu_01G8D89ityjVCxRTfqUFCzPR", BACKGROUND_AGENT, "local_agent");

    // Act.
    await reannounced(h);

    // Assert.
    expect(h.queries[0]?.query.calls.filter((call) => call.startsWith("backgroundTasks"))).toEqual([]);
  });
});

// ---------------------------------------------------------------------------
// A book with no rows yet is an ANSWER, not an unreachable store.
// ---------------------------------------------------------------------------

/**
 * `unknown_agent` on the re-announcement's read of this session's own book.
 *
 * A workspace created seconds ago has written no row, so the store answers
 * `unknown_agent` — its ordinary answer, which it records at info. Reading that
 * as "the record plane could not be reached" opened a `storeUnreachable`
 * session fault and made the daemon open a health fault over a store that was
 * reachable and answered correctly. The class separates the two: this one is an
 * empty live membership, every other one is the failure it always was.
 */
describe("re-announcing when the store holds no rows for this agent yet", () => {
  /** A session whose store reports live work but refuses this session's book. */
  async function sessionWithNoBookYet(
    error: PersistenceError,
  ): Promise<Harness> {
    const h = harness({ backgroundTasks: true });
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("b01")],
    });
    await started(h);
    await vendorRunsLive(h, "b01", "local_bash");
    h.persistence.openError = error;
    return h;
  }

  /** The unknown-agent refusal the store answers a book it holds no rows for. */
  function unknownAgent(): PersistenceError {
    return new PersistenceError(
      "unknown_agent",
      'unknown agent: agent "82d48acc" names no book of this store',
    );
  }

  /** The re-announcement frame of one new watch. */
  async function reannouncedLiveWork(
    h: Harness,
  ): Promise<conversationv1.AgentDetachedWork[] | undefined> {
    const watch = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[
      Symbol.asyncIterator
    ]();
    await watch.next();
    const second = await nextPush(watch);
    await watch.return?.();
    return second.frame.case === "sessionStarted" ? second.frame.value.liveWork : undefined;
  }

  it("serves an empty live membership", async () => {
    // Arrange.
    const h = await sessionWithNoBookYet(unknownAgent());

    // Act.
    const announced = await reannouncedLiveWork(h);

    // Assert.
    expect(announced).toEqual([]);
  });

  it("opens no session fault", async () => {
    // Arrange.
    const h = await sessionWithNoBookYet(unknownAgent());
    const before = h.engine.pushes.faultCount;

    // Act.
    await reannouncedLiveWork(h);

    // Assert.
    expect(h.engine.pushes.faultCount).toBe(before);
  });

  it("states the empty membership below warning level", async () => {
    // Arrange.
    const h = await sessionWithNoBookYet(unknownAgent());
    const before = logSinkMark();

    // Act.
    await reannouncedLiveWork(h);

    // Assert.
    expect(logLevelFor(before, "re-announcing an empty live membership")).toBe("debug");
  });

  it("still records storeUnreachable when the store cannot be reached", async () => {
    // Arrange.
    const h = await sessionWithNoBookYet(
      new PersistenceError("store_unavailable", "connect ECONNREFUSED"),
    );

    // Act.
    const kinds = await pushedUpdates(
      h,
      (update) =>
        update.case === "diagnostics" && update.value.health.case === "unhealthy"
          ? update.value.health.value.faults.map((fault) => fault.kind.case)
          : undefined,
      async () => {
        await reannouncedLiveWork(h);
      },
    );

    // Assert.
    expect(kinds.flat()).toContain("storeUnreachable");
  });
});

/**
 * The same class, on the StartSession reconciliation's read of the same book.
 *
 * Reconciliation opens no fault, but it warned "the book could not be read" on
 * every first watch of a brand-new workspace. It is not a lost book: it is a
 * book with nothing in it yet.
 */
describe("reconciling when the store holds no rows for this agent yet", () => {
  /** A session started against a store that refuses this agent's book. */
  async function startWithBookRefused(error: PersistenceError): Promise<number> {
    const h = harness({ backgroundTasks: true });
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("b01")],
    });
    h.persistence.openError = error;
    const before = logSinkMark();
    await started(h);
    return before;
  }

  it("states the empty book below warning level", async () => {
    // Arrange & Act.
    const before = await startWithBookRefused(
      new PersistenceError("unknown_agent", 'agent "82d48acc" names no book of this store'),
    );

    // Assert.
    expect(logLevelFor(before, "reconciliation describes live work from an empty book")).toBe(
      "debug",
    );
  });

  it("still warns when the book could not be read at all", async () => {
    // Arrange & Act.
    const before = await startWithBookRefused(
      new PersistenceError("store_unavailable", "connect ECONNREFUSED"),
    );

    // Assert.
    expect(logLevelFor(before, "the book could not be read for reconciliation")).toBe("warn");
  });
});

describe("foreground work on the 0.3.280 vendor, which starts a task for every call", () => {
  /** A FOREGROUND shell task, its spawning call still blocking on it. */
  const foregroundShell = async (h: Harness): Promise<void> => {
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: "b01",
      tool_use_id: "toolu_fg",
      task_type: "local_bash",
      is_backgrounded: false,
      description: "ls",
      uuid: "00000000-0000-4000-8000-0000000000e1",
      session_id: "s",
    } as never);
  };

  it("answers KillSession idle while only foreground work has a task", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await foregroundShell(h);

    // Act.
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert.
    expect(response.result.case === "success" ? response.result.value.closed?.how.case : undefined).toBe(
      "idle",
    );
  });

  it("refuses StopBash on a foreground shell, which is no detached run", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await foregroundShell(h);

    // Act.
    const response = await h.engine.stopBash(
      create(shimv1.StopBashRequestSchema, {
        work: create(conversationv1.DetachedWorkIdSchema, { value: "toolu_fg" }),
      }),
    );

    // Assert.
    expect(response.result.case === "failure" ? response.result.value.kind.case : undefined).toBe("unknownWork");
  });

  it("admits a foreground shell to the live set once its own tool result says it moved", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await foregroundShell(h);

    // Act.
    await h.engine.onSdkMessage({
      type: "user",
      message: { role: "user", content: [] },
      parent_tool_use_id: null,
      tool_use_result: { stdout: "", backgroundTaskId: "b01", timedOutAfterMs: 120_000 },
      uuid: "00000000-0000-4000-8000-0000000000e2",
      session_id: "s",
    } as never);
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert.
    expect(response.result.case).toBe("failure");
  });
});

describe("refreshing the context reading after a main-agent API response", () => {
  /** An API response as the vendor emits it, carrying usage unless told not to. */
  function apiResponse(opts: { parent?: string | null; usage?: boolean } = {}): SdkMessage {
    const message: Record<string, unknown> = { id: "msg_ctx", role: "assistant", content: [] };
    if (opts.usage !== false) {
      message.usage = {
        input_tokens: 10,
        output_tokens: 5,
        cache_creation_input_tokens: 0,
        cache_read_input_tokens: 0,
      };
    }
    return {
      type: "assistant",
      uuid: "ctx-assistant-uuid",
      session_id: "s",
      timestamp: new Date(1_000_000).toISOString(),
      parent_tool_use_id: opts.parent ?? null,
      message,
    } as never;
  }

  /** How many context probes the vendor has been asked for. */
  function probes(h: Harness): number {
    return h.queries[0]?.query.calls.filter((call) => call === "getContextUsage").length ?? 0;
  }

  /** Let every queued probe run to its push. */
  async function drained(): Promise<void> {
    await new Promise((resolve) => setImmediate(resolve));
  }

  /** A vendor whose probes each wait for the test to answer them. */
  function heldProbes(h: Harness): { answer: (total: number) => void; asked: () => number } {
    const pending: ((usage: ContextUsageLike) => void)[] = [];
    const query = h.queries[0]?.query;
    if (query === undefined) throw new Error("no query to hold");
    const base = query.contextUsage;
    query.getContextUsage = (): Promise<ContextUsageLike> =>
      new Promise((resolve) => {
        pending.push(resolve);
      });
    return {
      answer: (total) => {
        const next = pending.shift();
        if (next === undefined) throw new Error("no probe is waiting");
        next({ ...base, totalTokens: total });
      },
      asked: () => pending.length,
    };
  }

  it.each([
    { name: "a main-agent response carrying usage asks for one probe", message: () => apiResponse(), want: 1 },
    { name: "a subagent's response asks for none", message: () => apiResponse({ parent: "toolu_sub" }), want: 0 },
    { name: "a main-agent message with no usage asks for none", message: () => apiResponse({ usage: false }), want: 0 },
  ])("$name", async ({ message, want }) => {
    // Arrange.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const before = probes(h);

    // Act.
    await h.engine.onSdkMessage(answering(h, message()));
    await drained();

    // Assert.
    expect(probes(h) - before).toBe(want);
  });

  it("asks for no probe on a keep-alive's response", async () => {
    // Arrange: a keep-alive turn is open.
    const h = harness();
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("real-uuid")]);
    keepaliveNow(h);
    await drained();
    const before = probes(h);

    // Act.
    await h.engine.onSdkMessage(answering(h, apiResponse()));
    await drained();

    // Assert.
    expect(probes(h) - before).toBe(0);
  });

  it("pushes the refreshed reading while the turn is still open", async () => {
    // Arrange: the context has grown since the session's opening reading.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const query = h.queries[0]?.query;
    if (query === undefined) throw new Error("no query");
    query.contextUsage = { ...query.contextUsage, totalTokens: 4242 };

    // Act.
    const seen = await pushedUpdates(
      h,
      (update) =>
        update.case === "contextUsage" && update.value.totalTokens === 4242n ? update.value : undefined,
      async () => {
        await h.engine.onSdkMessage(apiResponse());
        await drained();
      },
    );

    // Assert.
    expect(seen).toHaveLength(1);
  });

  it("coalesces the responses that land while a refresh is queued", async () => {
    // Arrange: the first refresh is in flight and held by the vendor.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const held = heldProbes(h);
    await h.engine.onSdkMessage(apiResponse());
    await drained();

    // Act: three more responses land while it is held.
    await h.engine.onSdkMessage(apiResponse());
    await h.engine.onSdkMessage(apiResponse());
    await h.engine.onSdkMessage(apiResponse());
    held.answer(101);
    await drained();

    // Assert: they rode ONE queued probe.
    expect(held.asked()).toBe(1);
  });

  it("pushes a turn-end reading after the mid-turn reading it queued behind", async () => {
    // Arrange: a mid-turn refresh is held by the vendor.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const held = heldProbes(h);

    // Act: the turn ends while the refresh is still held, then the vendor
    // answers both probes in order.
    const seen = await pushedUpdates(
      h,
      (update) => (update.case === "contextUsage" ? update.value.totalTokens : undefined),
      async () => {
        await h.engine.onSdkMessage(apiResponse());
        await drained();
        const ending = h.engine.onSdkMessage(resultMessage());
        await drained();
        held.answer(110);
        await drained();
        held.answer(120);
        await ending;
        await drained();
      },
    );

    // Assert: the subscription opens on the session's standing reading (0),
    // then the two probes' readings arrive in the order they were asked for.
    expect(seen.filter((total) => total !== 0n)).toEqual([110n, 120n]);
  });

  /** A session whose next probe cannot even report its own failure. */
  async function unreportableProbe(): Promise<Harness> {
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const query = h.queries[0]?.query;
    if (query === undefined) throw new Error("no query");
    query.getContextUsage = () => Promise.reject(new Error("the vendor is busy"));
    vi.spyOn(h.engine.pushes, "fault").mockImplementationOnce(() => {
      throw new Error("the fault could not be recorded");
    });
    return h;
  }

  it("records a refresh that failed before it could push, at ERROR with its cause", async () => {
    // Arrange.
    const h = await unreportableProbe();
    const from = logSinkMark();

    // Act.
    await h.engine.onSdkMessage(apiResponse());
    await drained();

    // Assert.
    expect(logLevelFor(from, "the mid-turn context refresh failed")).toBe("error");
    expect(logContextFor(from, "the mid-turn context refresh failed")?.cause).toBe("the fault could not be recorded");
  });

  it("still runs the next probe after one failed outright", async () => {
    // Arrange: a refresh has failed before it could push.
    const h = await unreportableProbe();
    await h.engine.onSdkMessage(apiResponse());
    await drained();
    const query = h.queries[0]?.query;
    if (query === undefined) throw new Error("no query");
    let asked = 0;
    query.getContextUsage = (): Promise<ContextUsageLike> => {
      asked += 1;
      return Promise.resolve(query.contextUsage);
    };

    // Act.
    await h.engine.onSdkMessage(apiResponse());
    await drained();

    // Assert.
    expect(asked).toBe(1);
  });

  it("raises the context-usage fault when a mid-turn probe fails", async () => {
    // Arrange: the vendor answers the session's opening probe, then refuses.
    let answered = 0;
    const h = harness({
      onQueryCreated: (query) => {
        query.getContextUsage = async (): Promise<ContextUsageLike> => {
          answered += 1;
          if (answered > 1) throw new Error("the vendor is busy mid-turn");
          return query.contextUsage;
        };
      },
    });
    await started(h);
    await realPrompt(h, "turn-1");

    // Act.
    await h.engine.onSdkMessage(apiResponse());
    await drained();

    // Assert.
    const update = h.engine.pushes.diagnostics().update;
    if (update.case !== "diagnostics") throw new Error("diagnostics is the only arm here");
    const health = update.value.health;
    const components = health.case === "unhealthy" ? health.value.faults.map((fault) => fault.component) : [];
    expect(components).toContain("vendor-context-usage");
  });
});

describe("a compaction that failed in the open turn", () => {
  const failedStatus = (uuid: string): never =>
    ({
      type: "system",
      subtype: "status",
      compact_result: "failed",
      compact_error: "API Error: Request was aborted.",
      uuid,
      session_id: "s",
    }) as never;

  it("is stated to the fold of that turn's result, unstopped", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await h.engine.onSdkMessage(failedStatus("00000000-0000-4000-8000-0000000000e1"));

    // Act
    await h.engine.onSdkMessage(resultMessage("compact-result"));

    // Assert
    expect(h.fold.contexts.at(-1)?.compactionFailure).toEqual({
      error: "API Error: Request was aborted.",
      stopped: false,
    });
  });

  it("is stated as stopped when the turn was killed", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await h.engine.killTurn(
      create(shimv1.KillTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        force: false,
      }),
    );
    await h.engine.onSdkMessage(failedStatus("00000000-0000-4000-8000-0000000000e2"));

    // Act
    await h.engine.onSdkMessage(resultMessage("compact-result"));

    // Assert
    expect(h.fold.contexts.at(-1)?.compactionFailure?.stopped).toBe(true);
  });

  it("is consumed by that result, so the next message folds without it", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await h.engine.onSdkMessage(failedStatus("00000000-0000-4000-8000-0000000000e3"));
    await h.engine.onSdkMessage(resultMessage("compact-result"));

    // Act
    await h.engine.onSdkMessage(assistantMessage("after"));

    // Assert
    expect(h.fold.contexts.at(-1)?.compactionFailure).toBeUndefined();
  });
});

describe("the held stop command (KillTurn.commanded_by)", () => {
  const interjection = (): conversationv1.AgentInterruptedByUser =>
    create(conversationv1.AgentInterruptedByUserSchema, {
      command: { case: "interjection", value: create(conversationv1.AgentInterruptedByUserInterjectionSchema, {}) },
    });

  /** Kill the open real turn, stating `commandedBy` when given. */
  async function kill(h: Harness, turnId: string, commandedBy?: conversationv1.AgentInterruptedByUser): Promise<void> {
    await h.engine.killTurn(
      create(shimv1.KillTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: turnId }),
        force: false,
        ...(commandedBy === undefined ? {} : { commandedBy }),
      }),
    );
  }

  it("hands the stated command to the fold of the stopped turn's result", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await kill(h, "turn-1", interjection());

    // Act
    await h.engine.onSdkMessage(resultMessage("stopped-result"));

    // Assert
    expect(h.fold.contexts.at(-1)?.stopCommand?.command.case).toBe("interjection");
  });

  it("hands no command to the fold when the kill stated none", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await kill(h, "turn-1");

    // Act
    await h.engine.onSdkMessage(resultMessage("stopped-result"));

    // Assert
    expect(h.fold.contexts.at(-1)?.stopCommand).toBeUndefined();
  });

  it("is consumed by the stopped turn's result, so the next message folds without it", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await kill(h, "turn-1", interjection());
    await h.engine.onSdkMessage(resultMessage("stopped-result"));

    // Act
    await h.engine.onSdkMessage(assistantMessage("after-the-stop"));

    // Assert
    expect(h.fold.contexts.at(-1)?.stopCommand).toBeUndefined();
  });

  it("is retired unconsumed when a real turn opens, so it never reaches a later turn", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await kill(h, "turn-1", interjection());

    // Act
    await realPrompt(h, "turn-2");
    await h.engine.onSdkMessage(resultMessage("turn-2-result"));

    // Assert
    expect(h.fold.contexts.at(-1)?.stopCommand).toBeUndefined();
  });
});

/**
 * THE NETWORK RESUME, WIRED INTO THE SESSION (engine/network-resume.ts).
 *
 * The module's own suite owns classification, the loop and the window; this
 * block owns what only the session can answer: that its messages reach the
 * loop, that the resume is delivered to the vendor as the main agent's own
 * turn only when the main agent is idle, and that stand-down cancels the loop.
 */
describe("a background agent a network outage cut off", () => {
  const OUTAGE = "API Error: Can't reach the API server — check your internet or DNS (ENOTFOUND)";

  /** The vendor's account of agent a1 dying on an unreachable API. */
  async function cutOff(h: Harness): Promise<void> {
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_started",
      task_id: "a1",
      tool_use_id: "toolu_spawn",
      description: "a sweep",
      task_type: "local_agent",
      uuid: "00000000-0000-4000-8000-0000000000a1",
      session_id: "s",
    } as unknown as SdkMessage);
    await h.engine.onSdkMessage({
      type: "assistant",
      message: { model: "<synthetic>", content: [{ type: "text", text: OUTAGE }] },
      parent_tool_use_id: "toolu_spawn",
      error: "server_error",
      uuid: "00000000-0000-4000-8000-0000000000a2",
      session_id: "s",
    } as unknown as SdkMessage);
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "task_notification",
      task_id: "a1",
      tool_use_id: "toolu_spawn",
      status: "failed",
      output_file: "/tmp/a1.output",
      summary: `Agent "a sweep" failed: Agent terminated early due to an API error: ${OUTAGE} (error type server_error)`,
      uuid: "00000000-0000-4000-8000-0000000000a3",
      session_id: "s",
    } as unknown as SdkMessage);
  }

  /** One beat of the loop, and every send it caused let through. */
  async function beat(h: Harness): Promise<void> {
    h.networkScheduler.fire(0);
    await drainTurns();
  }

  it("waits on the session's one probe loop, beating every five seconds", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    await cutOff(h);

    // Assert
    expect(h.networkScheduler.intervals).toEqual([NETWORK_RESUME_PROBE_INTERVAL_MS]);
  });

  it("is continued by the main agent once the API is reachable", async () => {
    // Arrange
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);
    await cutOff(h);

    // Act
    await beat(h);

    // Assert
    expect(delivered.filter(isNetworkResumePrompt).map(resumePromptTargets)).toEqual([["a1"]]);
  });

  it("is not delivered while the API is unreachable", async () => {
    // Arrange
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);
    await cutOff(h);
    h.probe.reachable = false;

    // Act
    await beat(h);

    // Assert
    expect(delivered.filter(isNetworkResumePrompt)).toEqual([]);
  });

  it("waits while a real turn is open", async () => {
    // Arrange
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);
    await realPrompt(h, "turn-1");
    await cutOff(h);

    // Act
    await beat(h);

    // Assert
    expect(delivered.filter(isNetworkResumePrompt)).toEqual([]);
  });

  it("is delivered on the first beat after the open turn ends", async () => {
    // Arrange
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);
    await realPrompt(h, "turn-1");
    await cutOff(h);
    await beat(h);
    await h.engine.onSdkMessage(answering(h, resultMessage("turn-1-result")));

    // Act
    await beat(h);

    // Assert
    expect(delivered.filter(isNetworkResumePrompt)).toHaveLength(1);
  });

  /** Every adoption row the engine wrote, in order. */
  const adoptions = (h: Harness): conversationv1.AgentPrompt[] =>
    h.persistence.buffered.flatMap((entry) =>
      entry.item.kind === "prompt" && entry.item.prompt.origin === conversationv1.PromptOrigin.VENDOR_STARTED
        ? [entry.item.prompt]
        : [],
    );

  it("holds a StartTurn right after it behind the resume's turn rather than refusing it", async () => {
    // Arrange
    const h = harness({ drainPrompts: [] });
    await started(h);
    await cutOff(h);
    await beat(h);

    // Act
    const starting = startDuring(h, "turn-2");

    // Assert
    expect(await settledSoon(starting)).toBe(false);
  });

  it("opens the held StartTurn once the resume's own result ends its turn", async () => {
    // Arrange
    const h = harness({ drainPrompts: [] });
    await started(h);
    await cutOff(h);
    await beat(h);
    const resumeSend = h.minted.at(-1);
    const starting = startDuring(h, "turn-2");

    // Act
    await h.engine.onSdkMessage({
      ...resultMessage("resume-result"),
      user_message_uuid: resumeSend,
      user_message_uuids: [resumeSend],
    } as SdkMessage);

    // Assert
    expect((await starting).result.case).toBe("success");
  });

  it("sends the resume prompt under a client uuid of its own", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    await cutOff(h);

    // Act
    await beat(h);

    // Assert
    expect(sends.map((send) => send.uuid)).toEqual([h.minted.at(-1)]);
  });

  it("delivers the resume through the one shim-prompt delivery, named as the network resume", async () => {
    // Arrange
    const h = harness({ drainPrompts: [] });
    await started(h);
    await cutOff(h);
    const before = logSinkMark();

    // Act
    await beat(h);

    // Assert
    const submitted = logRecordsSince(before).filter(
      (record) => record.message === "submitted the shim's own prompt; the main agent answers it in an adopted turn",
    );
    expect(submitted.map((record) => record.context["prompt"])).toEqual([NETWORK_RESUME_SOURCE.label]);
  });

  it("sends the resume prompt under the uuid derived from its adopted turn's id", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    await cutOff(h);

    // Act
    await beat(h);
    await drainTurns();

    // Assert
    const adoptedTurn = [...h.persistence.durable, ...h.persistence.buffered].flatMap((entry) =>
      entry.item.kind === "prompt" && entry.item.prompt.origin === conversationv1.PromptOrigin.VENDOR_STARTED
        ? [entry.item.prompt.id?.value ?? ""]
        : [],
    );
    expect(sends.map((send) => send.uuid)).toEqual(adoptedTurn.map((turn) => promptVendorUuid(turn)));
  });

  it("matches the resume's reply by its echo, not by arriving next", async () => {
    // Arrange: the vendor runs a turn of its own ahead of the resume's answer.
    const h = harness({ drainPrompts: [] });
    await started(h);
    await cutOff(h);
    await beat(h);
    const resumeTurn = adoptions(h)[0]?.id?.value;
    await h.engine.onSdkMessage(assistantMessage("vendor-reply"));
    await h.engine.onSdkMessage(resultMessage("vendor-result"));

    // Act
    await h.engine.onSdkMessage(answering(h, assistantMessage("resume-reply")));

    // Assert
    const vendorTurn = adoptions(h)[1]?.id?.value;
    expect([h.fold.contexts.at(-1)?.turnId?.value === resumeTurn, vendorTurn !== resumeTurn]).toEqual([true, true]);
  });

  it("writes one VENDOR_STARTED prompt row for the resume's turn", async () => {
    // Arrange
    const h = harness({ drainPrompts: [] });
    await started(h);
    await cutOff(h);

    // Act
    await beat(h);

    // Assert
    expect(adoptions(h)).toHaveLength(1);
  });

  it("the resume turn's first reply adopts no second turn", async () => {
    // Arrange
    const h = harness({ drainPrompts: [] });
    await started(h);
    await cutOff(h);
    await beat(h);

    // Act
    await h.engine.onSdkMessage(answering(h, assistantMessage("resume-reply")));

    // Assert
    expect(adoptions(h)).toHaveLength(1);
  });

  it("the resume turn's result frees the slot for a StartTurn", async () => {
    // Arrange
    const h = harness({ drainPrompts: [] });
    await started(h);
    await cutOff(h);
    await beat(h);
    await h.engine.onSdkMessage(answering(h, resultMessage("resume-result")));

    // Act
    const response = await startDuring(h, "turn-2");

    // Assert
    expect(response.result.case).toBe("success");
  });

  it("stand-down cancels the probe loop", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await cutOff(h);

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    expect(h.networkScheduler.cleared).toBe(1);
  });

  /** Open a WatchSession on the engine. */
  function watch(h: Harness): AsyncIterator<shimv1.WatchSessionResponse> {
    return h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
  }

  /**
   * Every session update a watch yields up to a `queryDied` sentinel pushed
   * NOW, so the read is bounded by a frame the test itself put last.
   */
  async function updatesUntilSentinel(
    h: Harness,
    iterator: AsyncIterator<shimv1.WatchSessionResponse>,
  ): Promise<conversationv1.SessionUpdate[]> {
    h.engine.pushes.push(
      create(conversationv1.SessionUpdateSchema, {
        update: { case: "queryDied", value: create(conversationv1.SessionQueryDiedSchema, {}) },
      }),
    );
    const updates: conversationv1.SessionUpdate[] = [];
    for (;;) {
      const frame = await nextPush(iterator);
      if (frame.frame.case !== "update") continue;
      if (frame.frame.value.update.case === "queryDied") return updates;
      updates.push(frame.frame.value);
    }
  }

  /** The works of the last waiting set among `updates`. */
  function lastWaits(updates: conversationv1.SessionUpdate[]): string[] | undefined {
    const sets = updates.flatMap((update) =>
      update.update.case === "networkResumeWaits" ? [update.update.value.waits.map((wait) => wait.work?.value)] : [],
    );
    return sets.at(-1) as string[] | undefined;
  }

  it("states the standing wait to a consumer that opens after it", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await cutOff(h);

    // Act
    const iterator = watch(h);
    const updates = await updatesUntilSentinel(h, iterator);
    await iterator.return?.();

    // Assert
    expect(lastWaits(updates)).toEqual(["toolu_spawn"]);
  });

  it("states the wait to a consumer already watching when it opens", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const iterator = watch(h);

    // Act
    await cutOff(h);
    const updates = await updatesUntilSentinel(h, iterator);
    await iterator.return?.();

    // Assert
    expect(lastWaits(updates)).toEqual(["toolu_spawn"]);
  });

  it("states the resume's outcome on the session stream", async () => {
    // Arrange
    const h = harness({ drainPrompts: [] });
    await started(h);
    await cutOff(h);
    const iterator = watch(h);

    // Act
    await beat(h);
    const updates = await updatesUntilSentinel(h, iterator);
    await iterator.return?.();

    // Assert
    const outcomes = updates.flatMap((update) =>
      update.update.case === "networkResumeOutcome"
        ? [[update.update.value.work?.value, update.update.value.outcome.case]]
        : [],
    );
    expect(outcomes).toEqual([["toolu_spawn", "resumed"]]);
  });

  it("stand-down states the wait abandoned before the stream ends", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await cutOff(h);
    const iterator = watch(h);

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    const ends: (string | undefined)[] = [];
    for (let frame = await iterator.next(); frame.done !== true; frame = await iterator.next()) {
      const update = frame.value.frame.case === "update" ? frame.value.frame.value.update : undefined;
      if (update?.case === "networkResumeOutcome") ends.push(update.value.outcome.case);
    }
    expect(ends).toEqual(["abandoned"]);
  });

  it("the vendor query dying cancels the probe loop", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await cutOff(h);

    // Act
    (await untilQuery(h, 0)).query.end();
    await settledUntil(() => h.networkScheduler.cleared > 0);

    // Assert
    expect(h.networkScheduler.cleared).toBe(1);
  });
});

/**
 * A SUBAGENT RESUMED BY `SendMessage` AFTER THE SHIM RESTARTED (2026-09-27).
 *
 * The resume's `task_started` names the send, not the spawn, and a restarted
 * shim never saw the spawn — so its memory holds no pairing of the vendor task
 * locator with the agent. The store holds it (the sidecar wrote it with the
 * agent's rows), and the engine asks the store before the fold, at the
 * restore, and for the book an ask raised by the agent lands on.
 */
describe("a subagent resumed by a send whose spawn this process never saw", () => {
  const LOCATOR = "a5583";
  const SPAWN = create(conversationv1.AgentIdSchema, { value: "toolu_spawn" });
  const resumeStarted = {
    type: "system",
    subtype: "task_started",
    task_id: LOCATOR,
    tool_use_id: "toolu_send",
    task_type: "local_agent",
    description: "resumed",
    uuid: "00000000-0000-4000-8000-0000000000d1",
    session_id: "s",
  } as never as SdkMessage;

  /** A harness whose fold says the resume awaits the store, as the real fold would. */
  async function resumeHarness(options: Parameters<typeof harness>[0] = {}): Promise<Harness> {
    const h = harness(options);
    h.fold.awaitingFor = (message) => (message === resumeStarted ? LOCATOR : undefined);
    await started(h);
    return h;
  }

  it("hands the fold the store's agent BEFORE folding the resume", async () => {
    // Arrange.
    const h = await resumeHarness();
    h.persistence.vendorTasks.set(LOCATOR, { kind: "found", agent: SPAWN, commission: undefined });
    let learnedWhenFolded = -1;
    h.fold.entriesFor = (message) => {
      if (message === resumeStarted) learnedWhenFolded = h.fold.learned.length;
      return [];
    };

    // Act.
    await h.engine.onSdkMessage(resumeStarted);

    // Assert.
    expect(learnedWhenFolded).toBe(1);
  });

  it("asks the store scoped to this session's main agent, naming the locator", async () => {
    // Arrange.
    const h = await resumeHarness();
    const sessionId =
      h.queries[0]?.spec.binding.kind === "fresh" ? h.queries[0].spec.binding.sessionId : "";

    // Act.
    await h.engine.onSdkMessage(resumeStarted);

    // Assert.
    expect(h.persistence.vendorTaskLookups).toEqual([`${mainAgentId(sessionId).value}/${LOCATOR}`]);
  });

  it("records the store naming the agent at INFO", async () => {
    // Arrange.
    const h = await resumeHarness();
    h.persistence.vendorTasks.set(LOCATOR, { kind: "found", agent: SPAWN, commission: undefined });
    const before = logSinkMark();

    // Act.
    await h.engine.onSdkMessage(resumeStarted);

    // Assert.
    const named = logRecordsSince(before).filter(
      (record) => record.message === "the store named the agent a vendor task is running",
    );
    expect(named.map((record) => [record.level, record.context.agent, record.context.site])).toEqual([
      ["info", "toolu_spawn", "announcement"],
    ]);
  });

  it("records a store that names no agent at ERROR, with its answer", async () => {
    // Arrange.
    const h = await resumeHarness();
    const before = logSinkMark();

    // Act.
    await h.engine.onSdkMessage(resumeStarted);

    // Assert.
    const missed = logRecordsSince(before).filter(
      (record) => record.message === "the store named no agent for a vendor task this process cannot name itself",
    );
    expect(missed.map((record) => [record.level, record.context.detail])).toEqual([
      ["error", "not_found: no agent of this session's lineage is paired with the locator"],
    ]);
  });

  it("spends the resumed agent's calls under the cause of the turn whose send resumed it", async () => {
    // Arrange: a turn of a stated cause sends to the agent, and the store names it.
    const h = await resumeHarness();
    h.persistence.vendorTasks.set(LOCATOR, { kind: "found", agent: SPAWN, commission: undefined });
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-merge" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.MERGE_TEST_REPAIR,
      }),
    );
    const usage = { input_tokens: 3, output_tokens: 5, cache_read_input_tokens: 100, cache_creation_input_tokens: 0 };
    await h.engine.onSdkMessage(
      answering(h, {
        type: "assistant",
        uuid: "00000000-0000-4000-8000-0000000000d3",
        timestamp: new Date(1_000_000).toISOString(),
        session_id: "s",
        parent_tool_use_id: null,
        message: {
          id: "msg_send",
          role: "assistant",
          model: "claude-opus-5-5",
          content: [{ type: "tool_use", id: "toolu_send", name: "SendMessage", input: { to: LOCATOR, message: "more" } }],
          usage,
        },
      } as never),
    );
    const before = logSinkMark();

    // Act: the resume starts, and the resumed run calls under its spawn's id.
    await h.engine.onSdkMessage(resumeStarted);
    await h.engine.onSdkMessage({
      type: "assistant",
      uuid: "00000000-0000-4000-8000-0000000000d4",
      timestamp: new Date(1_000_000).toISOString(),
      session_id: "s",
      parent_tool_use_id: "toolu_spawn",
      message: { id: "msg_resumed", role: "assistant", model: "claude-haiku-5-5", content: [], usage },
    } as never);
    const spend = await statedSpend(h);

    // Assert
    expect(spend.map((e) => [e.agent, e.subagentType, e.cause, e.model])).toEqual([
      [conversationv1.VendorCallAgent.MAIN, "", conversationv1.VendorCallCause.MERGE, "claude-opus-5-5"],
      [conversationv1.VendorCallAgent.SUBAGENT, UNSTATED_SUBAGENT_TYPE, conversationv1.VendorCallCause.MERGE, "claude-haiku-5-5"],
    ]);
    expect(
      logRecordsSince(before).filter((record) => record.message === "a vendor call belongs to no turn whose cause was stated; it is counted under the unstated cause"),
    ).toEqual([]);
  });

  it("asks the store nothing for a message no task awaits", async () => {
    // Arrange.
    const h = await resumeHarness();

    // Act.
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000d2"));

    // Assert.
    expect(h.persistence.vendorTaskLookups).toEqual([]);
  });

  /** The ask a subagent raises under its vendor task id; its book is returned. */
  async function askBook(h: Harness): Promise<string | undefined> {
    const spec = h.queries[0]?.spec;
    if (spec === undefined) throw new Error("no query");
    const pending = spec.canUseTool("Bash", {}, {
      signal: new AbortController().signal,
      toolUseID: "toolu_asked",
      agentID: LOCATOR,
      requestId: "req_1",
    });
    await h.persistence.untilBuffered((entry) => entry.source.discriminator.includes("permission"));
    await h.engine.standDown("SIGTERM");
    await pending;
    const entry = h.persistence.buffered.find((buffered) => buffered.source.discriminator.includes("permission"));
    return entry?.agentId?.value;
  }

  it("credits a resumed agent's ask to the agent the fold named", async () => {
    // Arrange: the fold holds the pairing — its spawn, or the store's answer at the resume.
    const h = await resumeHarness();
    h.fold.knowledge.set(LOCATOR, { kind: "named", agent: SPAWN });

    // Act, Assert.
    expect(await askBook(h)).toBe("toolu_spawn");
  });

  it("credits a resumed agent's ask to the agent the store names, never to the send", async () => {
    // Arrange: the live table holds the task under the SEND that resumed it.
    const h = await resumeHarness();
    await h.engine.onSdkMessage(resumeStarted);
    h.fold.knowledge.set(LOCATOR, { kind: "not_its_spawn" });
    h.persistence.vendorTasks.set(LOCATOR, { kind: "found", agent: SPAWN, commission: undefined });

    // Act, Assert.
    expect(await askBook(h)).toBe("toolu_spawn");
  });

  it("lands an ask the store cannot name on the main agent, recorded at ERROR", async () => {
    // Arrange.
    const h = await resumeHarness();
    h.fold.knowledge.set(LOCATOR, { kind: "not_its_spawn" });
    const sessionId =
      h.queries[0]?.spec.binding.kind === "fresh" ? h.queries[0].spec.binding.sessionId : "";
    const before = logSinkMark();

    // Act.
    const book = await askBook(h);

    // Assert.
    expect(book).toBe(mainAgentId(sessionId).value);
    expect(
      logRecordsSince(before)
        .filter((record) => record.level === "error")
        .map((record) => record.context.site),
    ).toEqual(["permission"]);
  });

  /** One unit in the main book, as the store holds it. */
  function bookUnit(at: string, unit: string, item: conversationv1.AgentActivity["item"]): conversationv1.HistoryEntryAt {
    return create(conversationv1.HistoryEntryAtSchema, {
      at: create(conversationv1.HistoryPointerSchema, { value: at }),
      entry: create(conversationv1.HistoryEntrySchema, {
        entry: {
          case: "agentFrame",
          value: create(conversationv1.AgentFrameSchema, {
            result: {
              case: "update",
              value: create(conversationv1.AgentUpdateSchema, {
                update: {
                  case: "activity",
                  value: create(conversationv1.AgentActivitySchema, {
                    activityId: create(conversationv1.AgentActivityIdSchema, { value: unit }),
                    item,
                  }),
                },
              }),
            },
          }),
        },
      }),
    });
  }

  /** The main book after a resume: the send that reached `a5583`, and the spawn of `toolu_spawn`. */
  function resumedBook(): conversationv1.HistoryPage {
    return create(conversationv1.HistoryPageSchema, {
      entries: [
        bookUnit("2", "toolu_send", {
          case: "sendMessage",
          value: create(conversationv1.AgentSendMessageSchema, {
            result: {
              case: "success",
              value: create(conversationv1.AgentSendMessageSuccessSchema, {
                recipient: { case: "recipientAgentId", value: create(conversationv1.AgentIdSchema, { value: LOCATOR }) },
              }),
            },
          }),
        }),
        bookUnit("1", "toolu_spawn", {
          case: "subagent",
          value: create(conversationv1.AgentSubagentSchema, {
            result: {
              case: "start",
              value: create(conversationv1.AgentSubagentStartSchema, { createdAgentId: SPAWN }),
            },
          }),
        }),
      ],
      boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
    });
  }

  /** A restarted session whose store holds the resumed agent's send as live work. */
  function restoredHarness(): Harness {
    const h = harness({ backgroundTasks: true });
    h.persistence.live = create(storev1.GetLiveWorkSuccessSchema, {
      liveDetachedRuns: [ownedBySession("toolu_send")],
    });
    h.persistence.page = resumedBook();
    return h;
  }

  it("closes a send-resumed run at StartSession under the agent the store names: it ran in the replaced CLI process", async () => {
    // Arrange.
    const h = restoredHarness();
    h.persistence.vendorTasks.set(LOCATOR, { kind: "found", agent: SPAWN, commission: undefined });

    // Act.
    await started(h);

    // Assert.
    const closing = h.persistence.buffered.find((entry) => entry.upsertKey === "activity:toolu_send");
    const frame = closing?.item.kind === "frame" ? closing.item.frame : undefined;
    const activity = frame?.result.case === "update" && frame.result.value.update.case === "activity" ? frame.result.value.update.value : undefined;
    const failure =
      activity?.item.case === "subagent" && activity.item.value.result.case === "failure" ? activity.item.value.result.value : undefined;
    expect([failure?.cause.case, failure?.createdAgentId?.value]).toEqual(["lost", "toolu_spawn"]);
  });

  it("does not re-adopt the send-resumed run at StartSession", async () => {
    // Arrange.
    const h = restoredHarness();
    h.persistence.vendorTasks.set(LOCATOR, { kind: "found", agent: SPAWN, commission: undefined });

    // Act.
    const response = await started(h);

    // Assert.
    expect(response.result.case === "success" ? response.result.value.session?.liveWork : undefined).toEqual([]);
  });

  it("does not re-announce a send-resumed run the replaced CLI process ran", async () => {
    // THE REGRESSION (2026-10-07): StartSession closed this run lost because
    // it ran in the replaced process, and a later watch's re-announcement then
    // named it live again, read back out of the store's record. Liveness is
    // the vendor process's own level, and this process runs no such task.
    // Arrange.
    const h = restoredHarness();
    h.persistence.vendorTasks.set(LOCATOR, { kind: "found", agent: SPAWN, commission: undefined });
    await started(h);
    const watch = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
    await watch.next();

    // Act.
    const second = await nextPush(watch);
    await watch.return?.();

    // Assert.
    const live = second.frame.case === "sessionStarted" ? second.frame.value.liveWork : undefined;
    expect(live?.map((work) => work.work?.value)).toEqual([]);
  });

  /** The run the send woke, as its own row: a running beat under the send's id, placed after the send. */
  function resumedRunBeat(): conversationv1.HistoryEntryAt {
    return bookUnit("3", "toolu_send", {
      case: "subagent",
      value: create(conversationv1.AgentSubagentSchema, {
        result: {
          case: "update",
          value: create(conversationv1.AgentSubagentUpdateSchema, {}),
        },
      }),
    });
  }

  /** The send's own detachment, naming the agent it resumed. */
  function sendAnnouncement(): conversationv1.HistoryEntryAt {
    return create(conversationv1.HistoryEntryAtSchema, {
      at: create(conversationv1.HistoryPointerSchema, { value: "2a" }),
      entry: create(conversationv1.HistoryEntrySchema, {
        entry: {
          case: "agentFrame",
          value: create(conversationv1.AgentFrameSchema, {
            result: {
              case: "detachedWork",
              value: create(conversationv1.AgentDetachedWorkSchema, {
                work: create(conversationv1.DetachedWorkIdSchema, { value: "toolu_send" }),
                kind: create(conversationv1.DetachedWorkKindSchema, {
                  kind: { case: "subagent", value: create(conversationv1.DetachedWorkKindSubagentSchema, { agentId: SPAWN }) },
                }),
              }),
            },
          }),
        },
      }),
    });
  }

  /** The failure the closing of `activity:toolu_send` settles with, or undefined. */
  function sendClosing(h: Harness): conversationv1.AgentSubagentFailure | undefined {
    const closing = h.persistence.buffered.find((entry) => entry.upsertKey === "activity:toolu_send");
    const frame = closing?.item.kind === "frame" ? closing.item.frame : undefined;
    const activity = frame?.result.case === "update" && frame.result.value.update.case === "activity" ? frame.result.value.update.value : undefined;
    return activity?.item.case === "subagent" && activity.item.value.result.case === "failure" ? activity.item.value.result.value : undefined;
  }

  it("closes a send-resumed run under the agent the store names when the run's own row is newer than the send", async () => {
    // THE REGRESSION (2026-11-25, daemon-integration-tier-reorg): the run's
    // `resumed-run:<send>` row shares the send's id and is served first, and
    // taking it as the unit's minted an agent named by the send's id.
    // Arrange.
    const h = restoredHarness();
    const book = resumedBook();
    h.persistence.page = create(conversationv1.HistoryPageSchema, { ...book, entries: [resumedRunBeat(), ...book.entries] });
    h.persistence.vendorTasks.set(LOCATOR, { kind: "found", agent: SPAWN, commission: undefined });

    // Act.
    await started(h);

    // Assert.
    expect(sendClosing(h)?.createdAgentId?.value).toBe("toolu_spawn");
  });

  it("reads past the run's own row to the send on an older page", async () => {
    // Arrange.
    const h = restoredHarness();
    h.persistence.page = create(conversationv1.HistoryPageSchema, {
      entries: [resumedRunBeat(), sendAnnouncement()],
      boundary: { case: "more", value: create(conversationv1.HistoryMoreSchema, {}) },
    });
    h.persistence.olderPages = [resumedBook()];
    h.persistence.vendorTasks.set(LOCATOR, { kind: "found", agent: SPAWN, commission: undefined });

    // Act.
    await started(h);

    // Assert.
    expect([h.persistence.olderPageAfter.length, sendClosing(h)?.createdAgentId?.value]).toEqual([1, "toolu_spawn"]);
  });

  it("closes a send-resumed run the store names no agent for under the send's own id, at ERROR", async () => {
    // Arrange.
    const h = restoredHarness();
    const before = logSinkMark();

    // Act.
    await started(h);

    // Assert.
    const message = "the agent a send resumed could not be named; its run is closed under the send's own id";
    expect([
      logLevelFor(before, message),
      h.persistence.buffered.some((entry) => entry.upsertKey === "activity:toolu_send"),
    ]).toEqual(["error", true]);
  });
});

describe("a prompt's vendor uuid is derived from its turn id", () => {
  it("sends a StartTurn's prompt under the turn id's derived uuid", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);

    // Act
    await realPrompt(h, "0123456789abcdef");
    await drainTurns();

    // Assert
    expect(sends.map((send) => send.uuid)).toEqual(["6dd0ffc6-4a38-5e10-a69b-93b2fd0d5b5f"]);
  });

  it("sends a prompt joining the running turn under its own turn id's derived uuid", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    await realPrompt(h, "turn-1");

    // Act
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-2" }),
        said: textSaid("also this"),
        origin: conversationv1.PromptOrigin.USER_SENT,
        joinRunningTurn: true,
      }),
    );
    await drainTurns();

    // Assert
    expect(sends.map((send) => send.uuid)).toEqual([promptVendorUuid("turn-1"), promptVendorUuid("turn-2")]);
  });
});

describe("RollBackSession", () => {
  const rollBack = rollBackSessionRequestFor;

  /** The settles each harness's rollbacks stated, in order. */
  const settles = new WeakMap<Harness, conversationv1.SessionRollbackSettled[]>();

  /** Every session update each harness pushed while a rollback settled, in order. */
  const updatesSeen = new WeakMap<Harness, conversationv1.SessionUpdate[]>();

  /**
   * Roll back, and when the answer is success wait for the restart behind it to
   * settle (SessionRollbackSettled), recording the settle in `settles`.
   */
  async function settleRollBack(h: Harness, request: shimv1.RollBackSessionRequest): Promise<shimv1.RollBackSessionResponse> {
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    try {
      const response = await h.engine.rollBackSession(request);
      if (response.result.case !== "success") return response;
      for (;;) {
        const next = await stream.next();
        if (next.done === true) throw new Error("the session's pushes ended before the rollback settled");
        updatesSeen.set(h, [...(updatesSeen.get(h) ?? []), next.value]);
        if (next.value.update.case === "rollbackSettled") {
          settles.set(h, [...(settles.get(h) ?? []), next.value.update.value]);
          return response;
        }
      }
    } finally {
      await stream.return?.();
    }
  }

  /** The outcome arm of the last settle H's rollbacks stated. */
  const lastSettle = (h: Harness): conversationv1.SessionRollbackSettled | undefined => settles.get(h)?.at(-1);

  /** A user prompt record of `turn`, chained under `parent`. */
  const promptLine = (turn: string, parent: string | null): Record<string, unknown> => ({
    type: "user",
    uuid: promptVendorUuid(turn),
    parentUuid: parent,
    message: { role: "user", content: `prompt of ${turn}` },
  });

  /** An assistant record, chained under `parent`. */
  const answerLine = (uuid: string, parent: string): Record<string, unknown> => ({
    type: "assistant",
    uuid,
    parentUuid: parent,
    message: { role: "assistant", content: [{ type: "text", text: "ok" }] },
  });

  /** Three turns on disk: turn-0 (first), turn-1, turn-2, each answered. */
  const threeTurns = (): Record<string, unknown>[] => [
    promptLine("turn-0", null),
    answerLine("a0", promptVendorUuid("turn-0")),
    promptLine("turn-1", "a0"),
    answerLine("a1", promptVendorUuid("turn-1")),
    promptLine("turn-2", "a1"),
    answerLine("a2", promptVendorUuid("turn-2")),
  ];

  /** A started session whose transcript holds `lines`. */
  async function withTranscript(
    lines: Record<string, unknown>[],
    options: Parameters<typeof harness>[0] = {},
  ): Promise<Harness> {
    const h = harness(options);
    await started(h);
    writeTranscript(h.configDir, h.cwd, freshSessionId((await untilQuery(h, 0)).spec), lines);
    return h;
  }

  /** The failure arm a rollback answered, or "success". */
  const outcome = (response: shimv1.RollBackSessionResponse): string =>
    response.result.case === "failure" ? (response.result.value.cause.case ?? "unset") : (response.result.case ?? "unset");

  /** `task_started` for one shell run, attributed to whichever send is open. */
  const shellStarted = (h: Harness, taskId: string): SdkMessage =>
    answering(h, {
      type: "system",
      subtype: "task_started",
      task_id: taskId,
      tool_use_id: `toolu_${taskId}`,
      task_type: "local_bash",
      description: "sleep 600",
      uuid: `00000000-0000-4000-8000-0000000${taskId.padStart(5, "0")}`,
      session_id: "s",
    } as never);

  /** A turn that spawned one live shell and ended. */
  async function turnSpawning(h: Harness, turn: string, taskId: string): Promise<void> {
    await realPrompt(h, turn);
    await h.engine.onSdkMessage(shellStarted(h, taskId));
    await h.engine.onSdkMessage(answering(h, resultMessage(`${turn}-result`)));
  }

  it("refuses no_session when no session was started", async () => {
    // Arrange
    const h = harness();

    // Act
    const response = await settleRollBack(h, rollBack("turn-1", ["turn-1"]));

    // Assert
    expect(outcome(response)).toBe("noSession");
  });

  it("refuses prompt_not_recorded when the vendor has written no transcript", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const response = await settleRollBack(h, rollBack("turn-1", ["turn-1"]));

    // Assert
    expect(outcome(response)).toBe("promptNotRecorded");
  });

  it("refuses prompt_not_recorded when the transcript holds no record of the prompt", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());

    // Act
    const response = await settleRollBack(h, rollBack("turn-9", ["turn-9"]));

    // Assert
    expect(outcome(response)).toBe("promptNotRecorded");
  });

  describe("the conversation's first prompt", () => {
    /** The rotations H pushed while its rollbacks settled, as previous -> new ids. */
    const rotations = (h: Harness): { from: string; to: string }[] =>
      (updatesSeen.get(h) ?? []).flatMap((update) =>
        update.update.case === "identityRotated"
          ? [{ from: update.update.value.previousVendorSessionId, to: update.update.value.vendorSessionId }]
          : [],
      );

    it("empties the conversation after its turn ended, restarting as a fresh vendor session", async () => {
      // Arrange
      const h = await withTranscript(threeTurns());
      const original = freshSessionId((await untilQuery(h, 0)).spec);

      // Act
      const response = await settleRollBack(h, rollBack("turn-0", ["turn-0", "turn-1", "turn-2"]));

      // Assert
      const restarted = h.queries[1]?.spec;
      expect({
        outcome: outcome(response),
        settled: lastSettle(h)?.outcome.case,
        binding: restarted?.binding.kind,
        minted: restarted !== undefined && freshSessionId(restarted) !== "" && freshSessionId(restarted) !== original,
        resumeSessionAt: restarted?.resumeSessionAt,
        resumeDropsTurn: restarted?.resumeDropsTurn,
      }).toEqual({
        outcome: "success",
        settled: "resumedAtCut",
        binding: "fresh",
        minted: true,
        resumeSessionAt: undefined,
        resumeDropsTurn: undefined,
      });
    });

    it("rotates the identity to the fresh session once it booted", async () => {
      // Arrange
      const h = await withTranscript(threeTurns());
      const original = freshSessionId((await untilQuery(h, 0)).spec);

      // Act
      await settleRollBack(h, rollBack("turn-0", ["turn-0", "turn-1", "turn-2"]));

      // Assert
      const restarted = h.queries[1]?.spec;
      expect(rotations(h)).toEqual([{ from: original, to: restarted === undefined ? "" : freshSessionId(restarted) }]);
    });

    it("restores the files to the first prompt on the old query before it is closed", async () => {
      // Arrange
      const h = await withTranscript(threeTurns());
      const before = h.queries[0]?.query;
      if (before === undefined) throw new Error("no query");

      // Act
      await settleRollBack(h, rollBack("turn-0", ["turn-0", "turn-1", "turn-2"], "restore"));

      // Assert
      expect(before.calls.filter((call) => call.startsWith("rewindFiles") || call === "close")).toEqual([
        `rewindFiles:${promptVendorUuid("turn-0")}:dry`,
        `rewindFiles:${promptVendorUuid("turn-0")}:real`,
        "close",
      ]);
    });

    it("refuses unseen_prompt and keeps the conversation when a later prompt is not named", async () => {
      // Arrange
      const h = await withTranscript(threeTurns());

      // Act
      const response = await settleRollBack(h, rollBack("turn-0", ["turn-0", "turn-1"]));

      // Assert
      expect({ outcome: outcome(response), queries: h.queries.length }).toEqual({ outcome: "unseenPrompt", queries: 1 });
    });

    /**
     * The stop key on an unanswered first prompt: turn-0 runs, its prompt
     * delivered and not yet recorded, and the rollback stops the vendor, which
     * then writes `afterStop` and answers the stop.
     */
    async function rollingBackRunningFirst(afterStop: Record<string, unknown>[]): Promise<{
      h: Harness;
      response: shimv1.RollBackSessionResponse;
    }> {
      const h = harness();
      await started(h);
      await realPrompt(h, "turn-0");
      const before = h.queries[0]?.query;
      if (before === undefined) throw new Error("no query");
      const pending = settleRollBack(h, rollBack("turn-0", ["turn-0"]));
      await settledUntil(() => before.calls.includes("interrupt"));
      writeTranscript(h.configDir, h.cwd, freshSessionId((await untilQuery(h, 0)).spec), afterStop);
      await h.engine.onSdkMessage(answering(h, errorResultMessage({ errors: ["Interrupted by user"] })));
      return { h, response: await pending };
    }

    it("stops the running first turn and empties the conversation when the vendor recorded its prompt", async () => {
      // Arrange, Act
      const { h, response } = await rollingBackRunningFirst([promptLine("turn-0", null)]);

      // Assert
      expect({ outcome: outcome(response), binding: h.queries[1]?.spec.binding.kind, settled: lastSettle(h)?.outcome.case }).toEqual({
        outcome: "success",
        binding: "fresh",
        settled: "resumedAtCut",
      });
    });

    it("stops the running first turn and empties the conversation when the vendor dropped its prompt unrecorded", async () => {
      // Arrange, Act
      const { h, response } = await rollingBackRunningFirst([
        {
          type: "user",
          uuid: "m0",
          parentUuid: null,
          message: { role: "user", content: [{ type: "text", text: "[Request interrupted by user]" }] },
          droppedPromptUuids: [promptVendorUuid("turn-0")],
        },
      ]);

      // Assert
      expect({ outcome: outcome(response), binding: h.queries[1]?.spec.binding.kind, settled: lastSettle(h)?.outcome.case }).toEqual({
        outcome: "success",
        binding: "fresh",
        settled: "resumedAtCut",
      });
    });

    it("settles failed, resumes the old session whole and never rotates, when the fresh session dies at boot", async () => {
      // Arrange
      const h = await withTranscript(threeTurns(), {
        onQueryCreated: (query, _spec, index) => {
          if (index !== 1) return;
          query.supportedModels = () => Promise.reject(new Error("Claude Code process exited with code 1"));
          query.end();
        },
      });
      const original = freshSessionId((await untilQuery(h, 0)).spec);

      // Act
      await settleRollBack(h, rollBack("turn-0", ["turn-0", "turn-1", "turn-2"]));

      // Assert
      expect({
        settled: lastSettle(h)?.outcome.case,
        bindings: h.queries.map((created) => created.spec.binding),
        rotations: rotations(h),
      }).toEqual({
        settled: "failed",
        bindings: [
          { kind: "fresh", sessionId: original },
          { kind: "fresh", sessionId: expect.any(String) as string },
          { kind: "resume", resumeSessionId: original },
        ],
        rotations: [],
      });
    });

    it("records the emptied cut at INFO", async () => {
      // Arrange
      const h = await withTranscript(threeTurns());
      const from = logSinkMark();

      // Act
      await settleRollBack(h, rollBack("turn-0", ["turn-0", "turn-1", "turn-2"]));

      // Assert
      const message = "ROLLED BACK: the conversation is empty, and the vendor runs it as a fresh session";
      expect({ level: logLevelFor(from, message), context: logContextFor(from, message) }).toMatchObject({
        level: "info",
        context: { empties: true, to_before: "turn-0", outcome: "success" },
      });
    });
  });

  it("refuses unseen_prompt naming the first later prompt no dropped turn names", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());

    // Act
    const response = await settleRollBack(h, rollBack("turn-1", ["turn-1"]));

    // Assert
    expect(
      response.result.case === "failure" && response.result.value.cause.case === "unseenPrompt"
        ? response.result.value.cause.value.vendorPromptUuid
        : "",
    ).toBe(promptVendorUuid("turn-2"));
  });

  it("restarts the query at the prompt's parent and answers success keeping the files", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());

    // Act
    const response = await settleRollBack(h, rollBack("turn-1", ["turn-1", "turn-2"]));

    // Assert
    expect({ outcome: outcome(response), spec: h.queries[1]?.spec.resumeSessionAt }).toEqual({
      outcome: "success",
      spec: "a0",
    });
  });

  it("states no restored files when the files were kept", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());

    // Act
    const response = await settleRollBack(h, rollBack("turn-1", ["turn-1", "turn-2"]));

    // Assert
    expect(response.result.case === "success" ? response.result.value.filesRestored : "failed").toBeUndefined();
  });

  it("arms the vendor's guard with the prompt uuid when exactly one turn is dropped", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());

    // Act
    await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Assert
    expect(h.queries[1]?.spec.resumeDropsTurn).toBe(promptVendorUuid("turn-2"));
  });

  it("leaves the vendor's guard unarmed when several turns are dropped", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());

    // Act
    await settleRollBack(h, rollBack("turn-1", ["turn-1", "turn-2"]));

    // Assert
    expect(h.queries[1]?.spec).not.toHaveProperty("resumeDropsTurn");
  });

  it("resumes the same vendor session it rolls back", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());
    const vendorSessionId = freshSessionId((await untilQuery(h, 0)).spec);

    // Act
    await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Assert
    expect(h.queries[1]?.spec.binding).toEqual({ kind: "resume", resumeSessionId: vendorSessionId });
  });

  it("refuses files_not_restorable on the dry run and changes nothing", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());
    await realPrompt(h, "turn-3");
    const before = h.queries[0]?.query;
    if (before === undefined) throw new Error("no query");
    before.rewindDryRun = { canRewind: false, error: "No file checkpoint found for this message" };

    // Act
    const response = await settleRollBack(h, rollBack("turn-2", ["turn-2"], "restore"));

    // Assert
    expect({
      outcome: outcome(response),
      queries: h.queries.length,
      interrupted: before.calls.includes("interrupt"),
      rewound: before.calls.filter((call) => call.startsWith("rewindFiles")),
    }).toEqual({
      outcome: "filesNotRestorable",
      queries: 1,
      interrupted: false,
      rewound: [`rewindFiles:${promptVendorUuid("turn-2")}:dry`],
    });
  });

  it("relays the vendor's reason the files cannot be restored verbatim", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());
    const before = h.queries[0]?.query;
    if (before === undefined) throw new Error("no query");
    before.rewindDryRun = { canRewind: false, error: "No file checkpoint found for this message" };

    // Act
    const response = await settleRollBack(h, rollBack("turn-2", ["turn-2"], "restore"));

    // Assert
    expect(
      response.result.case === "failure" && response.result.value.cause.case === "filesNotRestorable"
        ? response.result.value.cause.value.vendorMessage
        : "",
    ).toBe("No file checkpoint found for this message");
  });

  it("reports every path the restore changed back", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());
    const before = h.queries[0]?.query;
    if (before === undefined) throw new Error("no query");
    before.rewindReal = { canRewind: true, filesChanged: ["/ws/a.ts", "/ws/b.ts"] };

    // Act
    const response = await settleRollBack(h, rollBack("turn-2", ["turn-2"], "restore"));

    // Assert
    expect(response.result.case === "success" ? response.result.value.filesRestored?.paths : []).toEqual([
      "/ws/a.ts",
      "/ws/b.ts",
    ]);
  });

  it("restores the files on the old query before it is closed", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());
    const before = h.queries[0]?.query;
    if (before === undefined) throw new Error("no query");

    // Act
    await settleRollBack(h, rollBack("turn-2", ["turn-2"], "restore"));

    // Assert
    expect(before.calls.filter((call) => call.startsWith("rewindFiles") || call === "close")).toEqual([
      `rewindFiles:${promptVendorUuid("turn-2")}:dry`,
      `rewindFiles:${promptVendorUuid("turn-2")}:real`,
      "close",
    ]);
  });

  it("stops the detached work the dropped turns spawned and leaves the rest running", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await turnSpawning(h, "turn-0", "t0");
    await turnSpawning(h, "turn-1", "t1");
    await turnSpawning(h, "turn-2", "t2");
    writeTranscript(h.configDir, h.cwd, freshSessionId((await untilQuery(h, 0)).spec), threeTurns());
    const before = h.queries[0]?.query;
    if (before === undefined) throw new Error("no query");

    // Act
    await settleRollBack(h, rollBack("turn-1", ["turn-1", "turn-2"], "restore"));

    // Assert
    expect(before.stoppedTasks).toEqual(["t1", "t2"]);
  });

  it("leaves detached work running when the files are kept", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await turnSpawning(h, "turn-2", "t2");
    writeTranscript(h.configDir, h.cwd, freshSessionId((await untilQuery(h, 0)).spec), threeTurns());
    const before = h.queries[0]?.query;
    if (before === undefined) throw new Error("no query");

    // Act
    await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Assert
    expect(before.stoppedTasks).toEqual([]);
  });

  it("interrupts the open turn and waits for its stop result before restarting", async () => {
    // Arrange: the turn opens BEFORE the transcript records its prompt, as the
    // vendor writes it; a prompt the transcript already records is refused.
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-2");
    writeTranscript(h.configDir, h.cwd, freshSessionId((await untilQuery(h, 0)).spec), threeTurns());
    const before = h.queries[0]?.query;
    if (before === undefined) throw new Error("no query");

    // Act
    const pending = h.engine.rollBackSession(rollBack("turn-2", ["turn-2"]));
    await settledUntil(() => before.calls.includes("interrupt"));
    const restartedBeforeStop = h.queries.length;
    await h.engine.onSdkMessage(answering(h, errorResultMessage({ errors: ["Interrupted by user"] })));
    const response = await pending;

    // Assert
    expect({ restartedBeforeStop, outcome: outcome(response) }).toEqual({ restartedBeforeStop: 1, outcome: "success" });
  });

  it("goes on once the shim concludes an interrupted turn whose stop result never comes within the bound", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-2");
    writeTranscript(h.configDir, h.cwd, freshSessionId((await untilQuery(h, 0)).spec), threeTurns());
    const before = h.queries[0]?.query;
    if (before === undefined) throw new Error("no query");
    vi.useFakeTimers({ toFake: ["setTimeout", "clearTimeout"] });
    onTestFinished(() => {
      vi.useRealTimers();
    });
    const pending = h.engine.rollBackSession(rollBack("turn-2", ["turn-2"]));
    await settledUntil(() => before.calls.includes("interrupt"));
    await settledUntil(() => false);
    const restartedBeforeBound = h.queries.length;

    // Act
    vi.advanceTimersByTime(200);
    vi.useRealTimers();
    const response = await pending;

    // Assert
    const concluded = [...h.persistence.durable, ...h.persistence.buffered].filter((entry) =>
      entry.source.vendorUuid.startsWith("stop-unanswered-"),
    );
    expect({ restartedBeforeBound, outcome: outcome(response), concluded: concluded.map((entry) => entry.turn?.value) }).toEqual({
      restartedBeforeBound: 1,
      outcome: "success",
      concluded: ["turn-2"],
    });
  });

  it("answers success at the cut, then settles refused with the vendor's words when the restarted query refuses it at boot", async () => {
    // Arrange
    const refusal = "Resume rejected by --resume-drops-turn: resuming at a1 would discard entries";
    const h = await withTranscript(threeTurns(), {
      onQueryCreated: (query, _spec, index) => {
        if (index !== 1) return;
        query.supportedModels = () => Promise.reject(new Error("Claude Code process exited with code 1"));
        query.emit(errorResultMessage({ errors: [refusal] }));
        query.end();
      },
    });

    // Act
    const response = await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Assert
    const settled = lastSettle(h);
    expect({
      answer: outcome(response),
      settled: settled?.outcome.case,
      words: settled?.outcome.case === "refused" ? settled.outcome.value.vendorMessage : "",
      dropped: settled?.droppedTurns.map((turn) => turn.value),
    }).toEqual({ answer: "success", settled: "refused", words: refusal, dropped: ["turn-2"] });
  });


  it("resumes the session plainly after the vendor refuses, and never retries the cut", async () => {
    // Arrange
    const h = await withTranscript(threeTurns(), {
      onQueryCreated: (query, _spec, index) => {
        if (index !== 1) return;
        query.supportedModels = () => Promise.reject(new Error("Claude Code process exited with code 1"));
        query.emit(errorResultMessage({ errors: ["Resume rejected by --resume-drops-turn: no"] }));
        query.end();
      },
    });

    // Act
    await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Assert
    expect(h.queries.map((created) => created.spec.resumeSessionAt ?? "plain")).toEqual(["plain", "a1", "plain"]);
  });

  it("settles failed, after resuming whole, when the restarted query dies at boot without refusing the cut", async () => {
    // Arrange
    const h = await withTranscript(threeTurns(), {
      onQueryCreated: (query, _spec, index) => {
        if (index !== 1) return;
        query.supportedModels = () => Promise.reject(new Error("Claude Code process exited with code 1"));
        query.end();
      },
    });

    // Act
    await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Assert
    const settled = lastSettle(h);
    expect(settled?.outcome.case === "failed" ? settled.outcome.value.detail : "").toMatch(/could not be created|did not|ended/);
    expect(h.queries.map((created) => created.spec.resumeSessionAt ?? "plain")).toEqual(["plain", "a1", "plain"]);
  });


  it("keeps the refused boot's error result out of the fold", async () => {
    // Arrange
    const h = await withTranscript(threeTurns(), {
      onQueryCreated: (query, _spec, index) => {
        if (index !== 1) return;
        query.supportedModels = () => Promise.reject(new Error("Claude Code process exited with code 1"));
        query.emit(errorResultMessage({ errors: ["Resume rejected by --resume-drops-turn: no"], uuid: "55555555-5555-4555-8555-555555555555" }));
        query.end();
      },
    });

    // Act
    await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Assert
    expect(h.fold.seen.filter((message) => message.uuid === "55555555-5555-4555-8555-555555555555")).toEqual([]);
  });

  /** A harness whose restarted query's boot waits until `release` is called. */
  async function withHeldBoot(): Promise<{ h: Harness; release: () => void }> {
    let release: () => void = () => undefined;
    const held = new Promise<void>((resolve) => {
      release = resolve;
    });
    const h = await withTranscript(threeTurns(), {
      onQueryCreated: (query, _spec, index) => {
        if (index !== 1) return;
        const boot = query.supportedModels.bind(query);
        query.supportedModels = () => held.then(() => boot());
      },
    });
    return { h, release };
  }

  it("answers success at the cut while the restarted vendor is still booting", async () => {
    // Arrange
    const { h, release } = await withHeldBoot();

    // Act
    const response = await h.engine.rollBackSession(rollBack("turn-2", ["turn-2"]));

    // Assert
    expect({ answer: outcome(response), restarted: h.queries.length }).toEqual({ answer: "success", restarted: 2 });
    release();
  });

  it("holds a StartTurn sent while the restart settles until the vendor has booted", async () => {
    // Arrange
    const { h, release } = await withHeldBoot();
    await h.engine.rollBackSession(rollBack("turn-2", ["turn-2"]));
    let started = false;

    // Act
    const sending = realPrompt(h, "turn-3").then(() => {
      started = true;
    });
    await settledUntil(() => h.queries.length === 2);
    const startedBeforeBoot = started;
    release();
    await sending;

    // Assert
    expect({ startedBeforeBoot, started }).toEqual({ startedBeforeBoot: false, started: true });
  });

  it("restates the last rollback's settle on every new session watch", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());
    await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Act
    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
    // THE OPENING IS THREE FRAMES: the seeded diagnostics, the re-announced
    // start, then the restated settle (no query has died).
    const frames: shimv1.WatchSessionResponse[] = [];
    for (let i = 0; i < 3; i++) {
      const next = await iterator.next();
      if (next.done === true) break;
      frames.push(next.value);
    }
    await iterator.return?.();

    // Assert
    const restated = frames.find(
      (frame) => frame.frame.case === "update" && frame.frame.value.update.case === "rollbackSettled",
    );
    expect(
      restated?.frame.case === "update" && restated.frame.value.update.case === "rollbackSettled"
        ? restated.frame.value.update.value.outcome.case
        : "none",
    ).toBe("resumedAtCut");
  });

  describe("the replaced vendor child", () => {
    // ONE VENDOR PROCESS WRITES THE TRANSCRIPT AT A TIME (2026-12-03): a
    // replacement spawned before the old child exited loaded the checkpoint
    // the child before it had left, and the vendor refused the cut.

    it("spawns the restarted vendor only once the replaced child has exited", async () => {
      // Arrange
      const h = await withTranscript(threeTurns());
      h.queries[0]?.spec.onChildSpawn?.();
      const settling = settleRollBack(h, rollBack("turn-2", ["turn-2"]));
      await settledUntil(() => h.queries[0]?.query.calls.includes("close") ?? false);
      for (let i = 0; i < 20; i++) await new Promise((resolve) => setImmediate(resolve));
      const spawnedBeforeExit = h.queries.length;

      // Act
      h.queries[0]?.spec.onChildExit?.({ code: 0, signal: null });
      await settling;

      // Assert
      expect({ spawnedBeforeExit, spawned: h.queries.length, settled: lastSettle(h)?.outcome.case }).toEqual({
        spawnedBeforeExit: 1,
        spawned: 2,
        settled: "resumedAtCut",
      });
    });

    it("spawns at once when the replaced query never spawned a child", async () => {
      // Arrange
      const h = await withTranscript(threeTurns());

      // Act
      await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

      // Assert
      expect({ spawned: h.queries.length, settled: lastSettle(h)?.outcome.case }).toEqual({
        spawned: 2,
        settled: "resumedAtCut",
      });
    });

    it("spawns at once when the replaced child already exited", async () => {
      // Arrange
      const h = await withTranscript(threeTurns());
      h.queries[0]?.spec.onChildSpawn?.();
      h.queries[0]?.spec.onChildExit?.({ code: 0, signal: null });

      // Act
      await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

      // Assert
      expect(lastSettle(h)?.outcome.case).toBe("resumedAtCut");
    });

    it("settles the rollback failed when the replaced child outlives its bound", async () => {
      // Arrange
      const h = await withTranscript(threeTurns(), { vendorExitBoundMs: 1 });
      h.queries[0]?.spec.onChildSpawn?.();

      // Act
      await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

      // Assert
      const settled = lastSettle(h)?.outcome;
      expect(settled?.case === "failed" ? settled.value.detail : settled?.case).toContain(
        "the replaced vendor child did not exit within 1ms",
      );
    });

    it("records the child that outlived its bound with the bound and its expected time", async () => {
      // Arrange
      const before = logSinkMark();
      const h = await withTranscript(threeTurns(), { vendorExitBoundMs: 1 });
      h.queries[0]?.spec.onChildSpawn?.();

      // Act
      await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

      // Assert
      const record = logContextFor(before, "the replaced vendor child did not exit; no replacement is spawned beside it");
      expect({ bound: record?.bound_ms, expected: record?.expected_ms, outcome: record?.outcome }).toEqual({
        bound: 1,
        expected: 254,
        outcome: "child_outlived_bound",
      });
    });
  });

  it("plans a second rollback on the conversation the vendor resumed, not on the dropped branch", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());
    await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Act
    const response = await settleRollBack(h, rollBack("turn-1", ["turn-1"]));

    // Assert
    expect({ outcome: outcome(response), fork: h.queries[2]?.spec.resumeSessionAt }).toEqual({
      outcome: "success",
      fork: "a0",
    });
  });

  it("records the landed rollback at INFO with its cut", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());
    const from = logSinkMark();

    // Act
    await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Assert
    expect({
      level: logLevelFor(from, "ROLLED BACK"),
      context: logContextFor(from, "ROLLED BACK"),
    }).toMatchObject({
      level: "info",
      context: {
        to_before: "turn-2",
        dropped_turns: ["turn-2"],
        vendor_prompt_uuid: promptVendorUuid("turn-2"),
        fork_point: "a1",
        resume_drops_turn: promptVendorUuid("turn-2"),
        outcome: "success",
      },
    });
  });

  it("records a refusal of the plan with its outcome", async () => {
    // Arrange
    const h = await withTranscript(threeTurns());
    const from = logSinkMark();

    // Act
    await settleRollBack(h, rollBack("turn-1", ["turn-1"]));

    // Assert
    expect(logContextFor(from, "a prompt the caller did not name")).toMatchObject({
      outcome: "unseen_prompt",
      unseen_prompt_uuid: promptVendorUuid("turn-2"),
    });
  });

  it("records the vendor's refusal of the cut at ERROR with its words", async () => {
    // Arrange
    const h = await withTranscript(threeTurns(), {
      onQueryCreated: (query, _spec, index) => {
        if (index !== 1) return;
        query.supportedModels = () => Promise.reject(new Error("Claude Code process exited with code 1"));
        query.emit(errorResultMessage({ errors: ["Resume rejected by --resume-drops-turn: no"] }));
        query.end();
      },
    });
    const from = logSinkMark();

    // Act
    await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Assert
    expect({
      level: logLevelFor(from, "REFUSED the rollback's cut"),
      context: logContextFor(from, "REFUSED the rollback's cut"),
    }).toMatchObject({
      level: "error",
      context: { outcome: "vendor_refused", detail: "Resume rejected by --resume-drops-turn: no" },
    });
  });
  /** A keep-alive prompt record of the shim's own, chained under `parent`. */
  const keepaliveLine = (uuid: string, parent: string): Record<string, unknown> => ({
    type: "user",
    uuid,
    parentUuid: parent,
    message: { role: "user", content: `${KEEPALIVE_PROMPT_MARKER}\nRespond with "." (1)` },
  });

  /** A background task's notification, delivered as a user record under `parent`. */
  const notificationLine = (uuid: string, parent: string): Record<string, unknown> => ({
    type: "user",
    uuid,
    parentUuid: parent,
    message: { role: "user", content: "<task-notification>done</task-notification>" },
  });

  it("cuts without arming the vendor's guard when a keep-alive sits past the fork point", async () => {
    // Arrange
    const h = await withTranscript([...threeTurns(), keepaliveLine("k2", "a2")]);

    // Act
    const response = await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Assert
    expect({ outcome: outcome(response), armed: h.queries[1]?.spec !== undefined && "resumeDropsTurn" in h.queries[1].spec }).toEqual({
      outcome: "success",
      armed: false,
    });
  });

  it("records why the vendor's guard was left unarmed", async () => {
    // Arrange
    const h = await withTranscript([...threeTurns(), keepaliveLine("k2", "a2")]);
    const from = logSinkMark();

    // Act
    await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Assert
    expect({
      level: logLevelFor(from, "the vendor's guard is not armed: an entry"),
      context: logContextFor(from, "the vendor's guard is not armed: an entry"),
    }).toMatchObject({ level: "info", context: { guard: "unattributable", record_uuid: "k2", fork_point: "a1" } });
  });

  it("refuses a files-restoring rollback unseen_prompt over a task notification, changing nothing", async () => {
    // Arrange
    const h = await withTranscript([...threeTurns(), notificationLine("n2", "a2")]);
    await realPrompt(h, "turn-3");
    const before = h.queries[0]?.query;
    if (before === undefined) throw new Error("no query");

    // Act
    const response = await settleRollBack(h, rollBack("turn-2", ["turn-2"], "restore"));

    // Assert
    expect({
      outcome: outcome(response),
      unseen: response.result.case === "failure" && response.result.value.cause.case === "unseenPrompt"
        ? response.result.value.cause.value.vendorPromptUuid
        : "",
      queries: h.queries.length,
      interrupted: before.calls.includes("interrupt"),
      rewound: before.calls.filter((call) => call.startsWith("rewindFiles")),
    }).toEqual({ outcome: "unseenPrompt", unseen: "n2", queries: 1, interrupted: false, rewound: [] });
  });

  it("records the up-front refusal of a files-restoring rollback with its record", async () => {
    // Arrange
    const h = await withTranscript([...threeTurns(), notificationLine("n2", "a2")]);
    const from = logSinkMark();

    // Act
    await settleRollBack(h, rollBack("turn-2", ["turn-2"], "restore"));

    // Assert
    expect({
      level: logLevelFor(from, "the vendor's guard would refuse"),
      context: logContextFor(from, "the vendor's guard would refuse"),
    }).toMatchObject({
      level: "info",
      context: { outcome: "unseen_prompt", unseen_prompt_uuid: "n2", why: "guardWouldRefuse" },
    });
  });

  it("keeps the files and cuts over the same task notification", async () => {
    // Arrange
    const h = await withTranscript([...threeTurns(), notificationLine("n2", "a2")]);

    // Act
    const response = await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Assert
    expect({ outcome: outcome(response), fork: h.queries[1]?.spec.resumeSessionAt }).toEqual({
      outcome: "success",
      fork: "a1",
    });
  });

  it("resumes at a landed rollback's cut after a later rollback is refused", async () => {
    // Arrange
    const h = await withTranscript(threeTurns(), {
      onQueryCreated: (query, _spec, index) => {
        if (index !== 2) return;
        query.supportedModels = () => Promise.reject(new Error("Claude Code process exited with code 1"));
        query.emit(errorResultMessage({ errors: ["Resume rejected by --resume-drops-turn: no"] }));
        query.end();
      },
    });
    await settleRollBack(h, rollBack("turn-2", ["turn-2"]));

    // Act
    await settleRollBack(h, rollBack("turn-1", ["turn-1"]));

    // Assert
    expect(h.queries.map((created) => created.spec.resumeSessionAt ?? "plain")).toEqual(["plain", "a1", "a0", "a1"]);
  });

  describe("a prompt the vendor dropped unrecorded", () => {
    /** The interrupt marker a stop leaves when the vendor dropped `turn`'s prompt unrecorded. */
    const droppingMarker = (uuid: string, parent: string, turn: string): Record<string, unknown> => ({
      type: "user",
      uuid,
      parentUuid: parent,
      message: { role: "user", content: [{ type: "text", text: "[Request interrupted by user]" }] },
      droppedPromptUuids: [promptVendorUuid(turn)],
    });

    /** Three answered turns, then turn-3's prompt dropped by a stop. */
    const droppedTurn3 = (): Record<string, unknown>[] => [...threeTurns(), droppingMarker("m3", "a2", "turn-3")];

    /**
     * A started session whose transcript holds three answered turns while
     * turn-3 runs, its prompt delivered and not yet recorded; the rollback of
     * turn-3 is under way and has interrupted the vendor, which then writes
     * `afterStop` and answers the stop.
     */
    async function rollingBackUnrecorded(afterStop: Record<string, unknown>[]): Promise<{
      h: Harness;
      response: shimv1.RollBackSessionResponse;
      from: number;
    }> {
      const h = await withTranscript(threeTurns());
      await realPrompt(h, "turn-3");
      const before = h.queries[0]?.query;
      if (before === undefined) throw new Error("no query");
      const from = logSinkMark();
      const pending = settleRollBack(h, rollBack("turn-3", ["turn-3"]));
      await settledUntil(() => before.calls.includes("interrupt"));
      writeTranscript(h.configDir, h.cwd, freshSessionId((await untilQuery(h, 0)).spec), afterStop);
      await h.engine.onSdkMessage(answering(h, errorResultMessage({ errors: ["Interrupted by user"] })));
      return { h, response: await pending, from };
    }

    it("resumes at the parent of the marker that names it", async () => {
      // Arrange
      const h = await withTranscript(droppedTurn3());

      // Act
      const response = await settleRollBack(h, rollBack("turn-3", ["turn-3"]));

      // Assert
      expect({ outcome: outcome(response), spec: h.queries[1]?.spec.resumeSessionAt }).toEqual({ outcome: "success", spec: "a2" });
    });

    it("leaves the vendor's guard unarmed, since no record names the turn", async () => {
      // Arrange
      const h = await withTranscript(droppedTurn3());

      // Act
      await settleRollBack(h, rollBack("turn-3", ["turn-3"]));

      // Assert
      expect(h.queries[1]?.spec).not.toHaveProperty("resumeDropsTurn");
    });

    it("records why the vendor's guard was left unarmed", async () => {
      // Arrange
      const h = await withTranscript(droppedTurn3());
      const from = logSinkMark();

      // Act
      await settleRollBack(h, rollBack("turn-3", ["turn-3"]));

      // Assert
      expect(logContextFor(from, "the vendor dropped the prompt unrecorded, so no record names the turn")).toMatchObject({
        guard: "prompt_dropped",
        prompt_place: "dropped",
      });
    });

    it("restores no files and asks the vendor for no rewind when nothing follows the marker", async () => {
      // Arrange
      const h = await withTranscript(droppedTurn3());
      const before = h.queries[0]?.query;
      if (before === undefined) throw new Error("no query");

      // Act
      const response = await settleRollBack(h, rollBack("turn-3", ["turn-3"], "restore"));

      // Assert
      expect({
        outcome: outcome(response),
        restored: response.result.case === "success" ? response.result.value.filesRestored?.paths : undefined,
        rewound: before.calls.filter((call) => call.startsWith("rewindFiles")),
      }).toEqual({ outcome: "success", restored: [], rewound: [] });
    });

    it("plans the open turn's unrecorded prompt after stopping the vendor, and resumes before it", async () => {
      // Arrange, Act
      const { h, response } = await rollingBackUnrecorded(droppedTurn3());

      // Assert
      expect({ outcome: outcome(response), spec: h.queries[1]?.spec.resumeSessionAt }).toEqual({ outcome: "success", spec: "a2" });
    });

    it("records that it stopped the vendor before planning the open turn's unrecorded prompt", async () => {
      // Arrange, Act
      const { from } = await rollingBackUnrecorded(droppedTurn3());

      // Assert
      expect(logContextFor(from, "stopping the vendor so the rollback is planned on its settled transcript")).toMatchObject({
        to_before: "turn-3",
        outcome: "prompt_not_recorded",
      });
    });

    it("refuses prompt_not_recorded when the stopped vendor recorded the prompt nowhere", async () => {
      // Arrange, Act
      const { h, response } = await rollingBackUnrecorded(threeTurns());

      // Assert
      expect({ outcome: outcome(response), queries: h.queries.length }).toEqual({ outcome: "promptNotRecorded", queries: 1 });
    });

    it("does not stop a running turn to plan a prompt that is not the open turn's", async () => {
      // Arrange
      const h = await withTranscript(threeTurns());
      await realPrompt(h, "turn-3");
      const before = h.queries[0]?.query;
      if (before === undefined) throw new Error("no query");

      // Act
      const response = await settleRollBack(h, rollBack("turn-9", ["turn-9", "turn-3"]));

      // Assert
      expect({ outcome: outcome(response), interrupted: before.calls.includes("interrupt") }).toEqual({
        outcome: "promptNotRecorded",
        interrupted: false,
      });
    });
  });

  describe("a resume after a rollback (StartSessionResume.rolled_back_turns)", () => {
    /** Resume `resume-1`, whose transcript holds `lines`, naming `rolledBack`; answers the first query's spec. */
    async function resumed(lines: Record<string, unknown>[], rolledBack: readonly string[]): Promise<QuerySpec> {
      const h = harness({ nowMs: 1_000_100 });
      writeTranscript(h.configDir, h.cwd, "resume-1", lines);
      const pending = h.engine.startSession(resumeRequest("resume-1", undefined, { rolledBackTurns: rolledBack }));
      const first = await untilQuery(h, 0);
      first.query.emit(initMessage({ sessionId: "resume-1" }));
      await pending;
      return first.spec;
    }

    it("resumes at the cut when the shim restarts before the next prompt", async () => {
      // Arrange, Act
      const spec = await resumed(threeTurns(), ["turn-2"]);

      // Assert
      expect(spec.resumeSessionAt).toBe("a1");
    });

    it("never arms the vendor's guard on a resume", async () => {
      // Arrange, Act
      const spec = await resumed(threeTurns(), ["turn-2"]);

      // Assert
      expect(spec).not.toHaveProperty("resumeDropsTurn");
    });

    it("resumes plainly once the next prompt started a branch at the fork point", async () => {
      // Arrange, Act
      const spec = await resumed(
        [...threeTurns(), promptLine("turn-3", "a1"), answerLine("a3", promptVendorUuid("turn-3"))],
        ["turn-2"],
      );

      // Assert
      expect(spec).not.toHaveProperty("resumeSessionAt");
    });

    it("resumes plainly when no turn was rolled back", async () => {
      // Arrange, Act
      const spec = await resumed(threeTurns(), []);

      // Assert
      expect(spec).not.toHaveProperty("resumeSessionAt");
    });

    it("resumes the whole conversation when the rolled-back prompt is before the newest compaction", async () => {
      // Arrange, Act
      const spec = await resumed(
        [
          ...threeTurns(),
          { type: "system", subtype: "compact_boundary", uuid: "b0", parentUuid: null, logicalParentUuid: "a2" },
          { type: "user", uuid: "s0", parentUuid: "b0", isCompactSummary: true, message: { role: "user", content: "summary" } },
        ],
        ["turn-2"],
      );

      // Assert
      expect(spec).not.toHaveProperty("resumeSessionAt");
    });

    it("records the cut it resumes at", async () => {
      // Arrange
      const from = logSinkMark();

      // Act
      await resumed(threeTurns(), ["turn-2"]);

      // Assert
      expect({
        level: logLevelFor(from, "resuming at the cut"),
        context: logContextFor(from, "resuming at the cut"),
      }).toMatchObject({
        level: "info",
        context: { rolled_back_turns: ["turn-2"], prompt_uuid: promptVendorUuid("turn-2"), resume_session_at: "a1" },
      });
    });

    /**
     * Resume `resume-1`, whose transcript holds three turns, with turn-0 rolled
     * back: the conversation was rolled back to empty.
     */
    async function resumedEmptied(): Promise<{ h: Harness; response: shimv1.StartSessionResponse; spec: QuerySpec; rotatedTo: string[] }> {
      const h = harness({ nowMs: 1_000_100 });
      writeTranscript(h.configDir, h.cwd, "resume-1", threeTurns());
      const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
      const pending = h.engine.startSession(resumeRequest("resume-1", undefined, { rolledBackTurns: ["turn-0"] }));
      const first = await untilQuery(h, 0);
      first.query.emit(initMessage({ sessionId: freshSessionId(first.spec) }));
      const response = await pending;
      const rotatedTo: string[] = [];
      for (;;) {
        const next = await stream.next();
        if (next.done === true) break;
        if (next.value.update.case !== "identityRotated") continue;
        rotatedTo.push(next.value.update.value.vendorSessionId);
        break;
      }
      await stream.return?.();
      return { h, response, spec: first.spec, rotatedTo };
    }

    it("starts a conversation rolled back to empty as a fresh vendor session under a minted id", async () => {
      // Arrange, Act
      const { response, spec } = await resumedEmptied();

      // Assert
      expect({
        outcome: response.result.case,
        binding: spec.binding.kind,
        minted: freshSessionId(spec) !== "" && freshSessionId(spec) !== "resume-1",
        resumeSessionAt: spec.resumeSessionAt,
      }).toEqual({ outcome: "success", binding: "fresh", minted: true, resumeSessionAt: undefined });
    });

    it("announces the rotation to the fresh vendor session", async () => {
      // Arrange, Act
      const { spec, rotatedTo } = await resumedEmptied();

      // Assert
      expect(rotatedTo).toEqual([freshSessionId(spec)]);
    });

    it("never judges a conversation rolled back to empty cold", async () => {
      // Arrange: long enough after the last request that a whole resume is
      // cold, as for the cold resume's compaction below.
      const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000 });
      writeTranscript(h.configDir, h.cwd, "resume-1", [
        ...threeTurns().slice(0, 5),
        assistantLine({ uuid: "a2", parentUuid: promptVendorUuid("turn-2") }),
      ]);

      // Act
      const pending = h.engine.startSession(resumeRequest("resume-1", undefined, { rolledBackTurns: ["turn-0"] }));
      const first = await untilQuery(h, 0);
      first.query.emit(initMessage({ sessionId: freshSessionId(first.spec) }));
      const response = await pending;

      // Assert
      expect({ outcome: response.result.case, binding: first.spec.binding.kind }).toEqual({ outcome: "success", binding: "fresh" });
    });

    it("summarizes a cold resume's compaction from the cut", async () => {
      // Arrange
      const prompts: string[] = [];
      const h = harness({ nowMs: 1_000_000 + 10 * 60 * 1000, onInferenceCreated: readingSummarizer(prompts) });
      writeTranscript(h.configDir, h.cwd, "resume-1", [
        ...threeTurns().slice(0, 5),
        assistantLine({ uuid: "a2", parentUuid: promptVendorUuid("turn-2") }),
      ]);
      const compact = create(conversationv1.SessionColdRemediationSchema, {
        remediation: {
          case: "compact",
          value: create(conversationv1.SessionColdCompactSchema, { scope: conversationv1.SessionCompactScope.ALL }),
        },
      });

      // Act
      const pending = startCompacted(h, resumeRequest("resume-1", compact, { rolledBackTurns: ["turn-2"] }));
      (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "resume-1" }));
      await pending;

      // Assert: turn-2's prompt is past the cut, so it is not what the summarizer read.
      expect([prompts[0]?.includes("prompt of turn-1"), prompts[0]?.includes("prompt of turn-2")]).toEqual([true, false]);
    });
  });
});

/**
 * THE VENDOR'S APPLIED EFFORT, pushed (SessionUpdate.effort_changed; owner
 * ruling 2026-10-02): once the session is up, and again whenever the level the
 * vendor's next request sends changes. Never while the vendor states none.
 */
describe("the applied effort the vendor states", () => {
  /** Every effort_changed level pushed while ACT ran. */
  function effortPushesWhile(h: Harness, act: () => Promise<void>): Promise<conversationv1.AgentEffortLevel[]> {
    return pushedUpdates(h, (update) => (update.case === "effortChanged" ? update.value.effectiveEffort : undefined), act);
  }

  it("is pushed once the session is up", async () => {
    // Arrange
    const h = harness({
      onQueryCreated: (query) => {
        query.appliedEffort = "medium";
      },
    });
    // Act
    const pushed = await effortPushesWhile(h, async () => {
      await started(h);
    });
    // Assert
    expect(pushed).toEqual([conversationv1.AgentEffortLevel.MEDIUM]);
  });

  it("is never pushed while the vendor states no level", async () => {
    // Arrange
    const h = harness();
    // Act
    const pushed = await effortPushesWhile(h, async () => {
      await started(h);
    });
    // Assert
    expect(pushed).toEqual([]);
  });

  it("is pushed again when a turn's end finds it changed", async () => {
    // Arrange
    const h = harness({
      onQueryCreated: (query) => {
        query.appliedEffort = "medium";
      },
    });
    // Act
    const pushed = await effortPushesWhile(h, async () => {
      await started(h);
      await h.engine.startTurn(
        create(shimv1.StartTurnRequestSchema, {
          turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
          said: textSaid("go"),
          origin: conversationv1.PromptOrigin.USER_SENT,
        }),
      );
      h.queries[0].query.appliedEffort = "low";
      h.queries[0]?.query.emit(resultMessage());
      await new Promise((resolve) => setImmediate(resolve));
      await new Promise((resolve) => setImmediate(resolve));
    });
    // Assert
    expect(pushed).toEqual([conversationv1.AgentEffortLevel.MEDIUM, conversationv1.AgentEffortLevel.LOW]);
  });

  it("is re-read after a model change", async () => {
    // Arrange
    const h = harness({
      onQueryCreated: (query) => {
        query.appliedEffort = "medium";
      },
    });
    // Act
    const pushed = await effortPushesWhile(h, async () => {
      await started(h);
      h.queries[0].query.appliedEffort = "high";
      await h.engine.setSessionModel(
        create(shimv1.SetSessionModelRequestSchema, {
          model: create(conversationv1.AgentModelSchema, { name: "claude-sonnet-5" }),
        }),
      );
    });
    // Assert
    expect(pushed).toEqual([conversationv1.AgentEffortLevel.MEDIUM, conversationv1.AgentEffortLevel.HIGH]);
  });

  it("is pushed by SetSessionEffort as the vendor states it", async () => {
    // Arrange
    const h = harness();
    // Act
    const pushed = await effortPushesWhile(h, async () => {
      await started(h);
      await h.engine.setSessionEffort(
        create(shimv1.SetSessionEffortRequestSchema, { effort: conversationv1.AgentEffortLevel.LOW }),
      );
    });
    // Assert
    expect(pushed).toEqual([conversationv1.AgentEffortLevel.LOW]);
  });

  it("states a failed read as a fault", async () => {
    // Arrange
    const h = harness({
      onQueryCreated: (query) => {
        query.getSettingsRejects = new Error("settings socket gone");
      },
    });
    // Act
    const details = await faultDetailsWhile(h, async () => {
      await started(h);
    });
    // Assert
    expect(details).toContain("getSettings failed: settings socket gone");
  });

  it("states no fault for a read whose query the session's teardown closed", async () => {
    // Arrange: the read is in flight when the session is killed.
    const h = harness();
    await started(h);
    let release!: () => void;
    let reached!: () => void;
    const inFlight = new Promise<void>((resolve) => {
      reached = resolve;
    });
    const query = h.queries[0].query;
    query.getSettingsGate = () => {
      reached();
      return new Promise<void>((resolve) => {
        release = resolve;
      });
    };
    query.getSettingsRejects = new Error("Query closed before response received");
    const mark = logSinkMark();
    // Act
    const read = h.engine.setSessionEffort(
      create(shimv1.SetSessionEffortRequestSchema, { effort: conversationv1.AgentEffortLevel.LOW }),
    );
    await inFlight;
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));
    release();
    await read;
    // Assert: no fault recorded, and the closed read stated at INFO.
    const records = logRecordsSince(mark);
    expect(records.filter((record) => JSON.stringify(record).includes("getSettings failed"))).toEqual([]);
    expect(records.map((record) => [record.level, record.message])).toContainEqual([
      "info",
      "the vendor query closed while its effort was being read; nothing is stated",
    ]);
  });

  it("states a level the vocabulary cannot name as a fault, never a guess", async () => {
    // Arrange
    const h = harness({
      onQueryCreated: (query) => {
        query.appliedEffort = "ultra" as never;
      },
    });
    // Act
    const details = await faultDetailsWhile(h, async () => {
      await started(h);
    });
    // Assert
    expect(details.some((detail) => detail.includes('"ultra"'))).toBe(true);
  });
});

describe("SetSessionEffort reads the level back from the vendor", () => {
  /** Start H, then ask for EFFORT with no turn open. */
  async function ask(h: Harness, effort: conversationv1.AgentEffortLevel): Promise<shimv1.SetSessionEffortResponse> {
    await started(h);
    return h.engine.setSessionEffort(create(shimv1.SetSessionEffortRequestSchema, { effort }));
  }

  it("answers the level the vendor applied, not the one asked for", async () => {
    // Arrange: the vendor runs `max` as `high` on this model.
    const h = harness({
      onQueryCreated: (query) => {
        query.appliedEffort = "high";
        query.appliedEffortPinned = true;
      },
    });
    // Act
    const response = await ask(h, conversationv1.AgentEffortLevel.MAX);
    // Assert
    expect(
      response.result.case === "success" ? response.result.value.effortChanged?.effectiveEffort : undefined,
    ).toBe(conversationv1.AgentEffortLevel.HIGH);
  });

  it("refuses when the vendor states no level after the change", async () => {
    // Arrange: an environment override sends none.
    const h = harness({
      onQueryCreated: (query) => {
        query.appliedEffort = null;
        query.appliedEffortPinned = true;
      },
    });
    // Act
    const response = await ask(h, conversationv1.AgentEffortLevel.HIGH);
    // Assert
    expect(response.result.case === "failure" ? response.result.value.detail : "").toMatch(/sends no effort level/);
  });

  it("refuses when the applied level cannot be read", async () => {
    // Arrange
    const h = harness();
    await started(h);
    h.queries[0].query.getSettingsRejects = new Error("settings socket gone");
    // Act
    const response = await h.engine.setSessionEffort(
      create(shimv1.SetSessionEffortRequestSchema, { effort: conversationv1.AgentEffortLevel.HIGH }),
    );
    // Assert
    expect(response.result.case === "failure" ? response.result.value.detail : "").toMatch(/could not be read: settings socket gone/);
  });
});

/**
 * THE SHIM TELLS AN UNREACHABLE NETWORK APART FROM A VENDOR ANSWER (owner
 * ruling, 2026-10-02): the retryable refusal says whose failure it was, and the
 * network fault stands on the session stream from the first request that
 * failed below an answer until the next one that reaches the vendor.
 */
describe("the network fault and the start's cause", () => {
  const AMPLE = 60_000;
  const OFFLINE = "getaddrinfo ENOTFOUND api.anthropic.com";

  /** The cause a retryable refusal carries, or undefined. */
  function retryCause(response: shimv1.StartSessionResponse): string | undefined {
    if (response.result.case !== "failure") return undefined;
    const cause = response.result.value.cause;
    if (cause.case !== "vendorStartFailed") return undefined;
    return cause.value.retry.case === "retryable" ? cause.value.retry.value.cause.case : undefined;
  }

  /** Whether the session's diagnostics stand on the network fault, and its detail. */
  function networkFault(h: ReturnType<typeof harness>): string | undefined {
    const update = h.engine.pushes.diagnostics().update;
    if (update.case !== "diagnostics" || update.value.health.case !== "unhealthy") return undefined;
    return update.value.health.value.faults.find((f) => f.kind.case === "networkUnreachable")?.detail;
  }

  it("names the network as the cause of a start the network failed", async () => {
    // Arrange.
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());

    // Act.
    (await untilQuery(h, 0)).query.emit(errorResultMessage({ errors: [OFFLINE] }));

    // Assert.
    expect(retryCause(await pending)).toBe("network");
  });

  it("names the vendor as the cause of a start the vendor failed", async () => {
    // Arrange.
    const h = harness({ liveSignalTimeoutMs: 5, holdLiveSignal: true });

    // Act.
    const response = await h.engine.startSession(freshRequest());

    // Assert.
    expect(retryCause(response)).toBe("vendor");
  });

  it("stands the network fault for a start the network failed", async () => {
    // Arrange.
    const h = harness({ initTimeoutMs: AMPLE, liveSignalTimeoutMs: AMPLE, holdLiveSignal: true });
    const pending = h.engine.startSession(freshRequest());

    // Act.
    (await untilQuery(h, 0)).query.emit(errorResultMessage({ errors: [OFFLINE] }));
    await pending;

    // Assert.
    expect(networkFault(h)).toContain("ENOTFOUND");
  });

  it("stands no network fault for a start the vendor failed", async () => {
    // Arrange.
    const h = harness({ liveSignalTimeoutMs: 5, holdLiveSignal: true });

    // Act.
    await h.engine.startSession(freshRequest());

    // Assert.
    expect(networkFault(h)).toBeUndefined();
  });

  it("resolves the network fault when a start reaches the vendor", async () => {
    // Arrange: an earlier attempt saw the network down.
    const h = harness();
    h.engine.pushes.fault(sessionFault({ kind: "networkUnreachable" }, "network", OFFLINE));

    // Act.
    await h.engine.startSession(freshRequest());

    // Assert.
    expect(networkFault(h)).toBeUndefined();
  });

  it("resolves the network fault on the next message the vendor produced", async () => {
    // Arrange.
    const h = harness();
    await h.engine.startSession(freshRequest());
    await h.engine.onSdkMessage(errorResultMessage({ errors: ["TypeError: fetch failed"] }));
    expect(networkFault(h)).toBeDefined();

    // Act.
    await h.engine.onSdkMessage({ type: "stream_event", event: { type: "ping" } } as unknown as SdkMessage);

    // Assert.
    expect(networkFault(h)).toBeUndefined();
  });

  it("stands the network fault for a mid-session request that failed below an answer", async () => {
    // Arrange.
    const h = harness();
    await h.engine.startSession(freshRequest());

    // Act.
    await h.engine.onSdkMessage(errorResultMessage({ errors: ["TypeError: fetch failed"] }));

    // Assert.
    expect(networkFault(h)).toBe("TypeError: fetch failed");
  });

  it("resolves the network fault from the probe loop when no further request comes", async () => {
    // Arrange: the last request failed below an answer, and nothing else is sent.
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(errorResultMessage({ errors: ["TypeError: fetch failed"] }));
    expect(networkFault(h)).toBeDefined();

    // Act: the API answers the loop's probe.
    h.networkScheduler.fire(0);
    await settledUntil(() => networkFault(h) === undefined);

    // Assert.
    expect(networkFault(h)).toBeUndefined();
  });

  it("stands the network fault when a request got no answer and the probe cannot reach the API", async () => {
    // Arrange: the vendor retries a request that got no first byte.
    const h = harness();
    await started(h);
    h.probe.reachable = false;
    await h.engine.onSdkMessage({
      type: "system",
      subtype: "api_retry",
      attempt: 1,
      max_retries: 0,
      retry_delay_ms: 0,
      error_status: null,
      error: "unknown",
      no_response: { waited_ms: 224000, retry_wait_ms: 599000 },
      uuid: "00000000-0000-4000-8000-0000000000a1",
      session_id: "s",
    } as unknown as SdkMessage);
    expect(networkFault(h)).toBeUndefined();

    // Act: the loop's probe cannot reach the API.
    h.networkScheduler.fire(0);
    await settledUntil(() => networkFault(h) !== undefined);

    // Assert
    expect(networkFault(h)).toBe("No response from API within 224000ms");
  });

  it("keeps the network fault while the probe loop finds the API unreachable", async () => {
    // Arrange.
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(errorResultMessage({ errors: ["TypeError: fetch failed"] }));
    h.probe.reachable = false;

    // Act.
    h.networkScheduler.fire(0);
    await settledUntil(() => h.probe.calls > 0);

    // Assert.
    expect(networkFault(h)).toBe("TypeError: fetch failed");
  });

  it("leaves a mid-session failure the vendor answered off the network fault", async () => {
    // Arrange.
    const h = harness();
    await h.engine.startSession(freshRequest());

    // Act.
    await h.engine.onSdkMessage(errorResultMessage({ errors: ["the budget is exhausted"] }));

    // Assert.
    expect(networkFault(h)).toBeUndefined();
  });
});

/**
 * A TASK MESSAGE THE FOLD CANNOT TYPE (2026-10-02 onward, workspace ship-gns).
 *
 * Only `task_started` states a task's kind, and a keep-alive rewind's new
 * vendor query re-reports an earlier query's ended shell as `stopped` with no
 * start and no type. The record holds the work's kind and end by its unit, so
 * the engine asks the store before the fold, and hands the fold the answer.
 */
describe("a task message whose kind the fold does not hold", () => {
  const UNIT = create(conversationv1.AgentActivityIdSchema, { value: "toolu_018xxcFy2bK97h1Xrh1KqbE2" });
  const rereported = {
    type: "system",
    subtype: "task_notification",
    task_id: "bujbjom65",
    tool_use_id: UNIT.value,
    status: "stopped",
    uuid: "00000000-0000-4000-8000-0000000000e1",
    session_id: "s",
  } as never as SdkMessage;

  /** A harness whose fold says the re-report awaits the store's kind, as the real fold would. */
  async function kindHarness(): Promise<Harness> {
    const h = harness();
    h.fold.awaitingKindFor = (message) => (message === rereported ? { taskId: "bujbjom65", unit: UNIT } : undefined);
    await started(h);
    return h;
  }

  it("hands the fold the store's answer BEFORE folding the message", async () => {
    // Arrange.
    const h = await kindHarness();
    h.persistence.detachedWorks.set(UNIT.value, { kind: "found", workKind: "bash", ended: true });
    let learnedWhenFolded = -1;
    h.fold.entriesFor = (message) => {
      if (message === rereported) learnedWhenFolded = h.fold.learnedKinds.length;
      return [];
    };

    // Act.
    await h.engine.onSdkMessage(rereported);

    // Assert.
    expect(learnedWhenFolded).toBe(1);
  });

  it("asks the store by the task's unit", async () => {
    // Arrange.
    const h = await kindHarness();

    // Act.
    await h.engine.onSdkMessage(rereported);

    // Assert.
    expect(h.persistence.detachedWorkLookups).toEqual([UNIT.value]);
  });

  it("hands the fold the answer for the task the fold named", async () => {
    // Arrange.
    const h = await kindHarness();
    h.persistence.detachedWorks.set(UNIT.value, { kind: "found", workKind: "bash", ended: false });

    // Act.
    await h.engine.onSdkMessage(rereported);

    // Assert.
    expect(h.fold.learnedKinds).toEqual([
      { taskId: "bujbjom65", answer: { kind: "found", workKind: "bash", ended: false } },
    ]);
  });

  it("records the store stating the work at INFO", async () => {
    // Arrange.
    const h = await kindHarness();
    h.persistence.detachedWorks.set(UNIT.value, { kind: "found", workKind: "bash", ended: true });
    const before = logSinkMark();

    // Act.
    await h.engine.onSdkMessage(rereported);

    // Assert.
    const stated = logRecordsSince(before).filter(
      (record) => record.message === "the store stated the work a task this process cannot type itself left as",
    );
    expect(stated.map((record) => [record.level, record.context.answer])).toEqual([["info", "found ended bash"]]);
  });

  it("records a store holding no such work at INFO, leaving the refusal to the fold", async () => {
    // Arrange.
    const h = await kindHarness();
    const before = logSinkMark();

    // Act.
    await h.engine.onSdkMessage(rereported);

    // Assert.
    const missed = logRecordsSince(before).filter(
      (record) => record.message === "the store holds no work for a task this process cannot type itself",
    );
    expect(missed.map((record) => record.level)).toEqual(["info"]);
  });

  it("records a store that could not answer at ERROR, with its failure", async () => {
    // Arrange.
    const h = await kindHarness();
    h.persistence.detachedWorks.set(UNIT.value, { kind: "failed", detail: "connect ECONNREFUSED" });
    const before = logSinkMark();

    // Act.
    await h.engine.onSdkMessage(rereported);

    // Assert.
    const failed = logRecordsSince(before).filter(
      (record) => record.message === "the store could not state the kind of a task this process cannot type itself",
    );
    expect(failed.map((record) => [record.level, record.context.answer])).toEqual([
      ["error", "failed: connect ECONNREFUSED"],
    ]);
  });

  it("asks the store nothing for a message no task awaits", async () => {
    // Arrange.
    const h = await kindHarness();

    // Act.
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000e2"));

    // Assert.
    expect(h.persistence.detachedWorkLookups).toEqual([]);
  });
});

/**
 * THE LIVE-WORK LEVEL (SessionUpdate.live_work; owner ruling 2026-10-07): the
 * set of work the vendor process holds running, pushed whenever it changes and
 * emptied when the process ends -- shells excepted, whose liveness is the
 * record's.
 */
describe("the live-work level the shim pushes", () => {
  /** Every level pushed while ACT ran, each as its sorted handles. */
  function levelsWhile(h: Harness, act: () => Promise<void>): Promise<string[][]> {
    return pushedUpdates(
      h,
      (update) => (update.case === "liveWork" ? update.value.liveWork.map((id) => id.value).sort() : undefined),
      act,
    );
  }

  it("names a background subagent the vendor started", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const levels = await levelsWhile(h, () => vendorRunsLive(h, "toolu_agent", "local_agent"));

    // Assert
    expect(levels).toContainEqual(["toolu_agent"]);
  });

  it("never names a shell", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const levels = await levelsWhile(h, () => vendorRunsLive(h, "toolu_shell", "local_bash"));

    // Assert
    expect(levels.flat()).not.toContain("toolu_shell");
  });

  it("names a monitor the vendor typed as a shell, read as the fold restates it", async () => {
    // Arrange: the fold restates the vendor's shell word to the monitor its call names.
    const h = harness();
    await started(h);
    h.fold.restateFor = (message) =>
      (message as { task_type?: string }).task_type === "local_bash"
        ? ({ ...message, task_type: "monitor" } as SdkMessage)
        : message;

    // Act
    const levels = await levelsWhile(h, () => vendorRunsLive(h, "toolu_watch", "local_bash"));

    // Assert
    expect(levels).toContainEqual(["toolu_watch"]);
  });

  it("hands the fold the restated task message", async () => {
    // Arrange
    const h = harness();
    await started(h);
    h.fold.restateFor = (message) =>
      (message as { task_type?: string }).task_type === "local_bash"
        ? ({ ...message, task_type: "monitor" } as SdkMessage)
        : message;

    // Act
    await vendorRunsLive(h, "toolu_watch", "local_bash");

    // Assert
    expect((h.fold.seen.at(-1) as { task_type?: string }).task_type).toBe("monitor");
  });

  it("pushes an unchanged level once", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const levels = await levelsWhile(h, async () => {
      await vendorRunsLive(h, "toolu_agent", "local_agent");
      await vendorRunsLive(h, "toolu_agent", "local_agent");
    });

    // Assert
    expect(levels.filter((level) => level.includes("toolu_agent"))).toHaveLength(1);
  });

  it("empties the level when the vendor process ends", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act: the work runs, then the session stands down (pushedUpdates).
    const levels = await levelsWhile(h, () => vendorRunsLive(h, "toolu_agent", "local_agent"));

    // Assert
    expect(levels.at(-1)).toEqual([]);
  });

  it("stamps the latest session contract revision on its opening", async () => {
    // Arrange
    const h = harness();

    // Act
    const response = await started(h);

    // Assert
    expect(response.result.case === "success" ? response.result.value.session?.contract : undefined).toBe(
      conversationv1.SessionContract.RESPONSE_WAIT_LEVEL,
    );
  });
});

/**
 * THE TURN'S WAIT ON THE VENDOR'S RESPONSE (conversation.v1.SessionResponseWait;
 * owner ruling 2026-11-30): awaiting from each request the main agent sends
 * until its response's first event, answered after.
 */
describe("the turn's wait on the vendor's response", () => {
  /** The first event of a streamed response; PARENT names a subagent's spawning call. */
  const messageStart = (uuid: string, parent: string | null = null): SdkMessage =>
    ({ type: "stream_event", uuid, session_id: "s", parent_tool_use_id: parent, event: { type: "message_start" } }) as never;

  /** The main agent's tool results going back to the vendor. */
  const toolResults = (uuid: string): SdkMessage =>
    ({
      type: "user",
      uuid,
      session_id: "s",
      parent_tool_use_id: null,
      message: { role: "user", content: [{ type: "tool_result", tool_use_id: "toolu_1", content: "ok" }] },
    }) as never;

  /** Every wait level pushed while ACT ran, as `turn:arm`. */
  function waitsWhile(h: Harness, act: () => Promise<void>): Promise<string[]> {
    return pushedUpdates(
      h,
      (update) =>
        update.case === "responseWait" ? `${update.value.turn?.value ?? ""}:${update.value.state.case ?? "unset"}` : undefined,
      act,
    );
  }

  it("pushes awaiting at the prompt, answered at each response's start, and awaiting when tool results go back", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const waits = await waitsWhile(h, async () => {
      await realPrompt(h, "turn-a");
      await h.engine.onSdkMessage(answering(h, messageStart("start-1")));
      await h.engine.onSdkMessage(toolResults("results-1"));
      await h.engine.onSdkMessage(answering(h, messageStart("start-2")));
    });

    // Assert
    expect(waits).toEqual(["turn-a:awaiting", "turn-a:answered", "turn-a:awaiting", "turn-a:answered"]);
  });

  it("does not answer the main agent's request with a subagent's response", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const waits = await waitsWhile(h, async () => {
      await realPrompt(h, "turn-a");
      await h.engine.onSdkMessage(messageStart("sub-start", "toolu_spawn"));
    });

    // Assert
    expect(waits).toEqual(["turn-a:awaiting"]);
  });

  it("pushes no wait for a keep-alive's turn", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const waits = await waitsWhile(h, () => keepaliveTurn(h, [messageStart("keepalive-start")]));

    // Assert
    expect(waits).toEqual([]);
  });

  it("starts no new wait for a prompt joining the running turn", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const waits = await waitsWhile(h, async () => {
      await realPrompt(h, "turn-a");
      await h.engine.onSdkMessage(answering(h, messageStart("start-1")));
      await sendJoin(h, "turn-b");
    });

    // Assert
    expect(waits).toEqual(["turn-a:awaiting", "turn-a:answered"]);
  });
});

/**
 * THE VENDOR'S ACTIVITY LEVEL AND THE STAND-DOWN AUTHORITY
 * (conversation.v1.SessionVendorActivity; owner ruling 2026-10-30): the shim
 * is the sole authority on whether its session may stand down, and it counts
 * the vendor's own state, which is busy across the span between a background
 * task's end and its hand-back turn's first reply -- the span a deploy's
 * replacement used to kill (2026-10-29, emudhra-cert-compromise-response).
 */
describe("the vendor's activity level", () => {
  /** The vendor stating its session state, as it does under CLAUDE_CODE_EMIT_SESSION_STATE_EVENTS. */
  function vendorState(state: string): SdkMessage {
    return { type: "system", subtype: "session_state_changed", state, uuid: `state-${state}`, session_id: "s" } as never;
  }

  /** Every activity level pushed while ACT ran, each as its arm. */
  function activityWhile(h: Harness, act: () => Promise<void>): Promise<string[]> {
    return pushedUpdates(
      h,
      (update) => (update.case === "vendorActivity" ? (update.value.state.case ?? "unknown") : undefined),
      act,
    );
  }

  /** The refusal's cause and the activity it names, or the outcome when it was not refused. */
  function refusalOf(response: shimv1.KillSessionResponse): { cause: string; activity: string } {
    const failure = response.result.case === "failure" ? response.result.value : undefined;
    if (failure === undefined) return { cause: response.result.case ?? "unset", activity: "" };
    const live = failure.cause.case === "live" ? failure.cause.value : undefined;
    return { cause: failure.cause.case ?? "unset", activity: live?.vendorActivity?.state.case ?? "unset" };
  }

  it("refuses an unforced KillSession while the vendor is busy with nothing the shim has seen start", async () => {
    // Arrange: a background task just ended and its hand-back turn is queued.
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(vendorState("running"));

    // Act
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    expect(refusalOf(response)).toEqual({ cause: "live", activity: "busy" });
  });

  it("records the vendor's busy state on the refusal", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(vendorState("running"));
    const mark = logSinkMark();

    // Act
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    const refusal = logRecordsSince(mark).find(
      (record) => record.message === "refused KillSession because the session is live and force was not set",
    );
    expect(refusal?.context.vendor_busy).toBe(true);
  });

  it("allows an unforced KillSession once the vendor states idle", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(vendorState("running"));
    await h.engine.onSdkMessage(vendorState("idle"));

    // Act
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    expect(response.result.case).not.toBe("failure");
  });

  it("reads a state it does not know as busy", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(vendorState("requires_action"));

    // Act
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    expect(refusalOf(response).activity).toBe("busy");
  });

  it("lets force stand a busy vendor down", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(vendorState("running"));

    // Act
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, { force: true }));

    // Assert
    expect(response.result.case).not.toBe("failure");
  });

  it("pushes busy and then idle as the vendor states them", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const levels = await activityWhile(h, async () => {
      await h.engine.onSdkMessage(vendorState("running"));
      await h.engine.onSdkMessage(vendorState("idle"));
    });

    // Assert: the level in force is replayed first, and the stand-down that
    // ends the collection states nothing new.
    expect(levels).toEqual(["idle", "busy", "idle"]);
  });

  it("pushes an unchanged level once", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const levels = await activityWhile(h, async () => {
      await h.engine.onSdkMessage(vendorState("running"));
      await h.engine.onSdkMessage(vendorState("running"));
    });

    // Assert
    expect(levels.filter((level) => level === "busy")).toHaveLength(1);
  });

  it("states idle when the vendor process ends", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act: the vendor is busy, then the session stands down (pushedUpdates).
    const levels = await activityWhile(h, () => h.engine.onSdkMessage(vendorState("running")));

    // Assert
    expect(levels.at(-1)).toBe("idle");
  });

  it("states the level on its opening", async () => {
    // Arrange
    const h = harness();

    // Act
    const response = await started(h);

    // Assert
    const session = response.result.case === "success" ? response.result.value.session : undefined;
    expect(session?.vendorActivity?.state.case).toBe("idle");
  });

  it("re-announces the level in force to a new watch", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(vendorState("running"));
    const iterator = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
    await iterator.next();

    // Act
    const second = await nextPush(iterator);
    await iterator.return?.();

    // Assert
    expect(second.frame.case === "sessionStarted" ? second.frame.value.vendorActivity?.state.case : "not-started").toBe(
      "busy",
    );
  });

  it("serves no busy for the vendor running the shim's own keep-alive", async () => {
    // Arrange
    const h = harness();
    await started(h);
    keepaliveNow(h);
    await new Promise((resolve) => setImmediate(resolve));

    // Act
    await h.engine.onSdkMessage(vendorState("running"));
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert
    expect(response.result.case).not.toBe("failure");
  });

  it("serves busy once the keep-alive ends with the vendor still owing work", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const levels = await activityWhile(h, () =>
      keepaliveTurn(h, [vendorState("running")]),
    );

    // Assert: the replayed idle, no busy during the keep-alive, busy once its
    // slot closed, and idle at the stand-down that ends the collection.
    expect(levels).toEqual(["idle", "busy", "idle"]);
  });
});

/** A spy on the engine's `pushes.push`. */
type PushSpy = { mock: { calls: unknown[][] } };

/**
 * Every update the engine pushed on ARM, in push order: the one projection of
 * the push spy the session-stream suites read their statements through.
 */
function pushedOfArm(spy: PushSpy, arm: conversationv1.SessionUpdate["update"]["case"]): conversationv1.SessionUpdate[] {
  return spy.mock.calls
    .map(([update]) => update as conversationv1.SessionUpdate)
    .filter((update) => update.update.case === arm);
}

/**
 * THE RUNTIME'S SLASH-COMMAND CATALOG, read and stated on the session stream.
 *
 * WHAT THIS GUARDS: that the composer's completions are the runtime's own
 * answer, read once the session is up and re-read with the session's other
 * pulled facts. A skill installed mid-session reaches it only through a new
 * vendor process ("the vendor's skill set", below). A read that fails is a
 * fault on its own component, never a silently empty catalog.
 */
describe("the slash-command catalog", () => {
  /** Every catalog the engine pushed, as name lists, in push order. */
  function statedCatalogs(spy: PushSpy): string[][] {
    return pushedOfArm(spy, "commandCatalog").map((update) =>
      update.update.case === "commandCatalog" ? update.update.value.commands.map((entry) => entry.name) : [],
    );
  }

  function faultComponents(h: Harness): string[] {
    const update = h.engine.pushes.diagnostics().update;
    if (update.case !== "diagnostics" || update.value.health.case !== "unhealthy") return [];
    return update.value.health.value.faults.map((fault) => fault.component);
  }

  async function closeTurn(h: Harness, turn: string): Promise<void> {
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: turn }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    h.queries[0]?.query.emit(resultMessage());
  }

  function commands(...names: string[]): SlashCommandLike[] {
    return names.map((name) => ({ name, description: `the ${name} command`, argumentHint: "" }));
  }

  it("states the runtime's catalog once the session is up", async () => {
    // Arrange.
    const h = harness({
      onQueryCreated: (query) => {
        query.commands = commands("merge-queue", "compact");
      },
    });
    const pushed = vi.spyOn(h.engine.pushes, "push");

    // Act.
    await started(h);

    // Assert.
    await untilPushed(h.engine.pushes, "expect(statedCatalogs(pushed)).toEqual([['merge-queue', 'compact']]);", () =>
      holds(() => {
        expect(statedCatalogs(pushed)).toEqual([["merge-queue", "compact"]]);
      }),
    );
  });

  it("states a changed catalog when a turn's end re-reads it", async () => {
    // Arrange.
    let current = commands("compact");
    const h = harness({
      onQueryCreated: (query) => {
        query.supportedCommands = async (): Promise<SlashCommandLike[]> => current;
      },
    });
    const pushed = vi.spyOn(h.engine.pushes, "push");
    await started(h);
    await untilPushed(h.engine.pushes, "expect(statedCatalogs(pushed)).toHaveLength(1);", () =>
      holds(() => {
        expect(statedCatalogs(pushed)).toHaveLength(1);
      }),
    );

    // Act.
    current = commands("compact", "new-skill");
    await closeTurn(h, "turn-1");

    // Assert.
    await untilPushed(h.engine.pushes, "expect(statedCatalogs(pushed).at(-1)).toEqual(['compact', 'new-skill']);", () =>
      holds(() => {
        expect(statedCatalogs(pushed).at(-1)).toEqual(["compact", "new-skill"]);
      }),
    );
  });

  /** Every catalog the engine pushed, as each entry's skill file, in push order. */
  function statedSkillFiles(spy: PushSpy): Array<Array<string | undefined>> {
    return pushedOfArm(spy, "commandCatalog").map((update) =>
      update.update.case === "commandCatalog" ? update.update.value.commands.map((entry) => entry.skillFile) : [],
    );
  }

  /** QUERY's context reading, listing SKILL with FILE. */
  function contextNaming(query: { contextUsage: ContextUsageLike }, skill: string, file: string): ContextUsageLike {
    return {
      ...query.contextUsage,
      skills: { totalSkills: 1, includedSkills: 1, tokens: 1, skillFrontmatter: [{ name: skill, source: "projectSettings", path: file, tokens: 1 }] },
    };
  }

  it("restates the catalog with each skill's file once the context reading lands", async () => {
    // Arrange: the context reading answers only once released.
    let release: () => void = () => undefined;
    const answered = new Promise<void>((resolve) => (release = resolve));
    const h = harness({
      onQueryCreated: (query) => {
        query.commands = commands("ceac-resource-usage", "compact");
        const usage = contextNaming(query, "ceac-resource-usage", "/w/.claude/skills/ceac-resource-usage/SKILL.md");
        query.getContextUsage = async (): Promise<ContextUsageLike> => {
          await answered;
          return usage;
        };
      },
    });
    const pushed = vi.spyOn(h.engine.pushes, "push");
    await started(h);
    await untilPushed(h.engine.pushes, "expect(statedSkillFiles(pushed)).toEqual([[undefined, undefined]]);", () =>
      holds(() => {
        expect(statedSkillFiles(pushed)).toEqual([[undefined, undefined]]);
      }),
    );

    // Act.
    release();

    // Assert.
    await untilPushed(h.engine.pushes, "expect(statedSkillFiles(pushed).at(-1)).toEqual([file, undefined]);", () =>
      holds(() => {
        expect(statedSkillFiles(pushed).at(-1)).toEqual(["/w/.claude/skills/ceac-resource-usage/SKILL.md", undefined]);
      }),
    );
  });

  it("states the catalog with each skill's file when the context reading landed first", async () => {
    // Arrange: the command read answers only once released.
    let release: () => void = () => undefined;
    const answered = new Promise<void>((resolve) => (release = resolve));
    let contextRead = false;
    const h = harness({
      onQueryCreated: (query) => {
        const usage = contextNaming(query, "ceac-resource-usage", "/w/SKILL.md");
        query.getContextUsage = async (): Promise<ContextUsageLike> => {
          contextRead = true;
          return usage;
        };
        query.supportedCommands = async (): Promise<SlashCommandLike[]> => {
          await answered;
          return commands("ceac-resource-usage");
        };
      },
    });
    const pushed = vi.spyOn(h.engine.pushes, "push");
    await started(h);
    await untilPushed(h.engine.pushes, "expect(contextRead).toBe(true);", () =>
      holds(() => {
        expect(contextRead).toBe(true);
        expect(pushedOfArm(pushed, "contextUsage")).not.toHaveLength(0);
      }),
    );
    expect(statedSkillFiles(pushed)).toEqual([]);

    // Act.
    release();

    // Assert.
    await untilPushed(h.engine.pushes, "expect(statedSkillFiles(pushed)).toEqual([['/w/SKILL.md']]);", () =>
      holds(() => {
        expect(statedSkillFiles(pushed)).toEqual([["/w/SKILL.md"]]);
      }),
    );
  });

  it("faults the catalog's own component when the read fails, and states no catalog", async () => {
    // Arrange.
    const h = harness({
      onQueryCreated: (query) => {
        query.supportedCommands = async (): Promise<SlashCommandLike[]> => {
          throw new Error("the vendor is busy");
        };
      },
    });
    const pushed = vi.spyOn(h.engine.pushes, "push");

    // Act.
    await started(h);

    // Assert.
    await untilPushed(h.engine.pushes, "expect(faultComponents(h)).toContain('vendor-command-catalog');", () =>
      holds(() => {
        expect(faultComponents(h)).toContain("vendor-command-catalog");
      }),
    );
    const update = h.engine.pushes.diagnostics().update;
    const details =
      update.case === "diagnostics" && update.value.health.case === "unhealthy"
        ? update.value.health.value.faults.map((fault) => fault.detail)
        : [];
    expect(details).toContain("supportedCommands failed: the vendor is busy");
    expect(statedCatalogs(pushed)).toEqual([]);
  });

  it("clears the catalog's fault when the next read answers", async () => {
    // Arrange.
    let reads = 0;
    const h = harness({
      onQueryCreated: (query) => {
        query.supportedCommands = async (): Promise<SlashCommandLike[]> => {
          reads += 1;
          if (reads === 1) throw new Error("the vendor is busy");
          return commands("compact");
        };
      },
    });
    await started(h);
    await untilPushed(h.engine.pushes, "expect(faultComponents(h)).toContain('vendor-command-catalog');", () =>
      holds(() => {
        expect(faultComponents(h)).toContain("vendor-command-catalog");
      }),
    );

    // Act.
    await closeTurn(h, "turn-1");

    // Assert.
    await untilPushed(h.engine.pushes, "expect(faultComponents(h)).not.toContain('vendor-command-catalog');", () =>
      holds(() => {
        expect(faultComponents(h)).not.toContain("vendor-command-catalog");
      }),
    );
  });
});

/**
 * THE VENDOR'S SKILL SET, watched on disk.
 *
 * WHAT THIS GUARDS: the vendor loads its skills once, at its start, so a skill
 * installed mid-session reaches the catalog only through a new vendor process.
 * The engine watches the directories the vendor loads from and states the set
 * stale (SessionSkillsChanged) at the first change, as a level a late watch is
 * caught up on, so the daemon replaces the shim at its next idle point.
 */
describe("the vendor's skill set", () => {
  /** Every skills-changed statement the engine pushed, as path lists. */
  function statedStale(spy: PushSpy): string[][] {
    return pushedOfArm(spy, "skillsChanged").map((update) =>
      update.update.case === "skillsChanged" ? update.update.value.paths : [],
    );
  }

  /** A harness whose account root holds a skills directory, and that directory's path. */
  function withSkills(): { h: Harness; fsys: FakeSkillWatchFs; skills: string } {
    const fsys = new FakeSkillWatchFs();
    const h = harness({ skillWatchFs: fsys });
    const skills = `${h.configDir}/skills`;
    fsys.mkdir(skills);
    return { h, fsys, skills };
  }

  it("states nothing while the skills are unchanged", async () => {
    // Arrange.
    const { h } = withSkills();
    const pushed = vi.spyOn(h.engine.pushes, "push");

    // Act.
    await started(h);

    // Assert.
    expect(statedStale(pushed)).toEqual([]);
  });

  it("states the set stale when a skill is installed mid-session", async () => {
    // Arrange.
    const { h, fsys, skills } = withSkills();
    const pushed = vi.spyOn(h.engine.pushes, "push");
    await started(h);

    // Act.
    fsys.mkdir(`${skills}/zettel-workspaces`);
    fsys.fire(skills, "zettel-workspaces");

    // Assert.
    expect(statedStale(pushed)).toEqual([[`${skills}/zettel-workspaces`]]);
  });

  it("records the change at INFO, naming what changed", async () => {
    // Arrange.
    const { h, fsys, skills } = withSkills();
    await started(h);

    // Act.
    const records = logRecordsDuring(() => fsys.fire(skills, "new-skill"));

    // Assert.
    expect(
      records.some(
        (record) =>
          record.level === "info" &&
          record.message.includes("the vendor's skill set changed on disk") &&
          record.context["changed"] === `${skills}/new-skill`,
      ),
    ).toBe(true);
  });

  it("states it once however many changes follow", async () => {
    // Arrange.
    const { h, fsys, skills } = withSkills();
    const pushed = vi.spyOn(h.engine.pushes, "push");
    await started(h);

    // Act.
    fsys.fire(skills, "one");
    fsys.fire(skills, "two");

    // Assert.
    expect(statedStale(pushed)).toEqual([[`${skills}/one`]]);
  });

  it("catches a watch opened after the change up on the stale set", async () => {
    // Arrange.
    const { h, fsys, skills } = withSkills();
    await started(h);
    fsys.fire(skills, "late-skill");

    // Act.
    const iterator = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    const seen: string[] = [];
    for (;;) {
      // A queued frame resolves in the microtask queue; the immediate fires
      // only once the queue is drained, so it marks the end of what was queued.
      const next = await Promise.race([
        iterator.next(),
        new Promise<undefined>((resolve) => setImmediate(() => resolve(undefined))),
      ]);
      if (next === undefined || next.done === true) break;
      seen.push(next.value.update.case ?? "");
    }

    // Assert.
    expect(seen).toContain("skillsChanged");
  });

  it("arms the watch before the vendor query exists", async () => {
    // Arrange.
    const fsys = new FakeSkillWatchFs();
    let watchedBeforeQuery = false;
    const h = harness({
      skillWatchFs: fsys,
      onQueryCreated: () => {
        watchedBeforeQuery = fsys.watches.size > 0;
      },
    });

    // Act.
    await started(h);

    // Assert.
    expect(watchedBeforeQuery).toBe(true);
  });

  it("watches the worktree's skills directory as well as the account's", async () => {
    // Arrange.
    const { h, fsys } = withSkills();
    fsys.mkdir(`${h.cwd}/.claude/skills`);

    // Act.
    await started(h);

    // Assert.
    expect(fsys.watching(`${h.cwd}/.claude/skills`)).toBe(true);
  });

  it("closes no platform watch when KillSession tears the session down", async () => {
    // Arrange.
    const { h, fsys } = withSkills();
    await started(h);
    const closes = fsys.closes;

    // Act.
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

    // Assert.
    expect(fsys.closes).toBe(closes);
  });

  it("states nothing for a change after KillSession tears the session down", async () => {
    // Arrange.
    const { h, fsys, skills } = withSkills();
    await started(h);
    await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));
    const pushed = vi.spyOn(h.engine.pushes, "push");

    // Act.
    fsys.mkdir(`${skills}/after-teardown`);
    fsys.fire(skills, "after-teardown");

    // Assert.
    expect(statedStale(pushed)).toEqual([]);
  });
});

describe("GetForkPoint and ForkSession", () => {
  /** Start turn `turnId` and answer it with one assistant record, leaving it open. */
  async function turnWithReply(h: Harness, turnId: string, replyUuid: string): Promise<string> {
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: turnId }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    const send = h.minted.at(-1) ?? "";
    await h.engine.onSdkMessage(answering(h, assistantMessage(replyUuid)));
    return send;
  }

  /** Conclude the open turn with its result. */
  async function conclude(h: Harness): Promise<void> {
    h.queries[0]?.query.emit(answering(h, resultMessage()));
    await new Promise((resolve) => setImmediate(resolve));
  }

  function success(response: shimv1.GetForkPointResponse): shimv1.GetForkPointSuccess {
    if (response.result.case !== "success") throw new Error(`expected a fork point, got ${response.result.case ?? "nothing"}`);
    return response.result.value;
  }

  it("answers the whole transcript from a shim with no session", async () => {
    // Arrange
    const h = harness();

    // Act
    const point = success(await h.engine.getForkPoint(create(shimv1.GetForkPointRequestSchema, {})));

    // Assert
    expect(point.point?.extent.case).toBe("whole");
    expect(point.uninheritedTurns).toEqual([]);
  });

  it("answers the concluded turn's last record once a turn ends", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await turnWithReply(h, "turn-1", "00000000-0000-4000-8000-0000000000a1");
    await conclude(h);

    // Act
    const point = success(await h.engine.getForkPoint(create(shimv1.GetForkPointRequestSchema, {})));

    // Assert
    expect(point.point?.extent).toMatchObject({
      case: "throughRecord",
      value: { record: { value: "00000000-0000-4000-8000-0000000000a1" } },
    });
  });

  it("names a turn in flight as uninherited and cuts before its prompt when none concluded", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const send = await turnWithReply(h, "turn-1", "00000000-0000-4000-8000-0000000000a1");

    // Act
    const point = success(await h.engine.getForkPoint(create(shimv1.GetForkPointRequestSchema, {})));

    // Assert
    expect(point.point?.extent).toMatchObject({ case: "beforeRecord", value: { record: { value: send } } });
    expect(point.uninheritedTurns.map((turn) => turn.value)).toEqual(["turn-1"]);
  });

  it.each([
    { name: "answers nothing_finished when the turn in flight opens the transcript", before: [], expected: "failure" },
    { name: "still cuts before the opener when an earlier record precedes it", before: ["00000000-0000-4000-8000-0000000000e1"], expected: "success" },
  ])("$name", async ({ before, expected }) => {
    // Arrange
    const h = harness();
    const response = await started(h);
    const vendorSessionId = response.result.case === "success" ? (response.result.value.session?.vendorSessionId ?? "") : "";
    const send = await turnWithReply(h, "turn-1", "00000000-0000-4000-8000-0000000000a1");
    writeTranscript(h.configDir, h.cwd, vendorSessionId, [
      ...before.map((uuid) => ({ type: "assistant", uuid })),
      { type: "user", uuid: send },
      { type: "assistant", uuid: "00000000-0000-4000-8000-0000000000a1" },
    ]);
    const mark = logSinkMark();

    // Act
    const answer = await h.engine.getForkPoint(create(shimv1.GetForkPointRequestSchema, {}));

    // Assert
    expect(answer.result.case).toBe(expected);
    if (expected === "failure") {
      const failure = answer.result.case === "failure" ? answer.result.value : undefined;
      expect(failure?.cause.case).toBe("nothingFinished");
      expect(failure?.detail).toContain("no finished turn precedes it");
      expect(logRecordsSince(mark).some((record) => record.message === "named no fork point: the turn in flight is the conversation's first")).toBe(true);
    } else {
      expect(success(answer).point?.extent).toMatchObject({ case: "beforeRecord", value: { record: { value: send } } });
    }
  });

  it("forgets the fork point when the conversation rotates to a new transcript", async () => {
    // Arrange
    const h = harness();
    const response = await started(h);
    const original = response.result.case === "success" ? (response.result.value.session?.vendorSessionId ?? "") : "";
    await turnWithReply(h, "turn-1", "00000000-0000-4000-8000-0000000000a1");
    await conclude(h);
    await h.engine.onSdkMessage({
      type: "conversation_reset",
      new_conversation_id: "an-id-nothing-uses",
      uuid: "00000000-0000-4000-8000-000000000009",
      session_id: original,
    } as never);
    await h.engine.onSdkMessage(initMessage({ sessionId: "the-id-the-session-moved-to" }));
    await new Promise((resolve) => setImmediate(resolve));

    // Act
    const point = success(await h.engine.getForkPoint(create(shimv1.GetForkPointRequestSchema, {})));

    // Assert
    expect(point.point?.extent.case).toBe("whole");
  });

  it("refuses a fork once the session has started", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const mark = logSinkMark();

    // Act
    const response = await h.engine.forkSession(
      create(shimv1.ForkSessionRequestSchema, {
        parentVendorSessionId: "parent",
        parentWorkspaceDir: "/parent",
        parentAccountRoot: "/accounts/parent",
        point: create(shimv1.ForkPointSchema, { extent: { case: "whole", value: create(shimv1.ForkPointWholeSchema, {}) } }),
      }),
    );

    // Assert
    expect(response.result.case === "failure" ? response.result.value.cause.case : "").toBe("alreadyStarted");
    expect(logRecordsSince(mark).filter((record) => record.level === "error")).toMatchObject([
      {
        message: "a fork was asked of a shim whose session already started",
        context: { parent_vendor_session_id: "parent", detail: expect.stringContaining("already started") as unknown },
      },
    ]);
  });

  it("forks before any session starts, through the installed vendor fork", async () => {
    // Arrange
    const forks: string[] = [];
    const h = harness({
      forkVendorSession: (spec) => {
        forks.push(spec.parentSessionId);
        return Promise.reject(new Error("the parent is not under this root"));
      },
    });

    // Act
    const response = await h.engine.forkSession(
      create(shimv1.ForkSessionRequestSchema, {
        parentVendorSessionId: "parent",
        parentWorkspaceDir: "/parent",
        parentAccountRoot: "/accounts/parent",
        point: create(shimv1.ForkPointSchema, { extent: { case: "whole", value: create(shimv1.ForkPointWholeSchema, {}) } }),
      }),
    );

    // Assert: no parent transcript exists under the parent's account root, so
    // the fork is refused before the vendor is asked, naming that root.
    expect(response.result.case === "failure" ? response.result.value.cause.case : "").toBe("unknownSession");
    expect(response.result.case === "failure" ? response.result.value.detail : "").toContain("/accounts/parent/projects/");
    expect(forks).toEqual([]);
  });
});

describe("the vendor-error retry", () => {
  const failure = (failed: conversationv1.AgentFailure["failure"]): conversationv1.AgentFrame["result"] => ({
    case: "failure",
    value: create(conversationv1.AgentFailureSchema, { failure: failed }),
  });

  const OVERLOADED = failure({
    case: "apiRequestFailed",
    value: create(conversationv1.ApiRequestFailedSchema, {
      message: "API Error: overloaded",
      kind: { case: "overloaded", value: create(conversationv1.ApiOverloadedSchema, {}) },
    }),
  });

  const BLOCKING_LIMIT = failure({
    case: "blockingLimit",
    value: create(conversationv1.AgentStoppedAtBlockingLimitSchema, {}),
  });

  /** A real turn whose records end in RESULT. */
  async function failedTurn(
    h: Harness,
    turnId: string,
    records: SdkMessage[],
    result: conversationv1.AgentFrame["result"],
  ): Promise<void> {
    h.fold.resultFor = () => result;
    await realTurn(h, turnId, records);
    await drainTurns();
  }

  /** An unforced KillSession's refusal as cause and the activity it names, or the outcome when not refused. */
  async function unforcedKill(h: Harness): Promise<{ cause: string; activity: string }> {
    const response = await h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));
    const failure = response.result.case === "failure" ? response.result.value : undefined;
    if (failure === undefined) return { cause: response.result.case ?? "unset", activity: "" };
    const live = failure.cause.case === "live" ? failure.cause.value : undefined;
    return { cause: failure.cause.case ?? "unset", activity: live?.vendorActivity?.state.case ?? "unset" };
  }

  it("stays live while a retry is owed, so nothing that waits for freeness takes the shim", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    await failedTurn(h, "turn-1", [], OVERLOADED);

    // Assert
    expect(await unforcedKill(h)).toEqual({ cause: "live", activity: "busy" });
  });

  it("stays live when the vendor states idle while a retry is owed", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await failedTurn(h, "turn-1", [], OVERLOADED);

    // Act
    await h.engine.onSdkMessage({ type: "system", subtype: "session_state_changed", state: "idle", uuid: "state-idle", session_id: "s" } as never);

    // Assert
    expect(await unforcedKill(h)).toEqual({ cause: "live", activity: "busy" });
  });

  /**
   * The failed terminal's retry promise, read at the moment each terminal is
   * WRITTEN: the fold's terminal frame rides its entries, as the real fold's
   * does, and each write is read before anything after it can stamp the frame.
   */
  function promisesAtWrite(h: Harness): (number | undefined)[] {
    const promises: (number | undefined)[] = [];
    const fold = h.fold.onSdkMessage.bind(h.fold);
    h.fold.onSdkMessage = (message, context) => {
      const output = fold(message, context);
      if (output.turnEnded === undefined) return output;
      return { entries: [...output.entries, foldEntry({ kind: "frame", frame: output.turnEnded.frame }, `terminal-${message.uuid}`)], turnEnded: output.turnEnded };
    };
    const write = h.persistence.write.bind(h.persistence);
    h.persistence.write = (entries) => {
      for (const entry of entries) {
        if (entry.item.kind === "frame" && entry.item.frame.result.case === "failure") {
          promises.push(entry.item.frame.result.value.retryPromised?.attempt);
        }
      }
      write(entries);
    };
    return promises;
  }

  it("writes a retried failure's terminal already carrying the retry it promises", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const promises = promisesAtWrite(h);

    // Act
    await failedTurn(h, "turn-1", [], OVERLOADED);

    // Assert
    expect(promises).toEqual([1]);
  });

  it("writes a failure nothing retries with no promise", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const promises = promisesAtWrite(h);

    // Act
    await failedTurn(h, "turn-1", [], failure({
      case: "apiRequestFailed",
      value: create(conversationv1.ApiRequestFailedSchema, {
        message: "API Error: invalid request",
        kind: { case: "invalidRequest", value: create(conversationv1.ApiInvalidRequestSchema, {}) },
      }),
    }));

    // Assert
    expect(promises).toEqual([undefined]);
  });

  it("schedules a retry after a turn that failed on a retryable API failure", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    await failedTurn(h, "turn-1", [], OVERLOADED);

    // Assert
    expect(h.retryScheduler.pendingTimeout()?.delayMs).toBe(VENDOR_ERROR_RETRY_INTERVAL_MS);
  });

  it("delivers the retry prompt to the vendor when the interval elapses", async () => {
    // Arrange
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);
    await failedTurn(h, "turn-1", [], OVERLOADED);

    // Act
    h.retryScheduler.fireTimeout();
    await drainTurns();

    // Assert
    expect(delivered.filter(isVendorErrorRetryPrompt)).toHaveLength(1);
  });

  it("delivers the retry through the one shim-prompt delivery, named as the vendor-error retry", async () => {
    // Arrange
    const h = harness({ drainPrompts: [] });
    await started(h);
    await failedTurn(h, "turn-1", [], OVERLOADED);
    const before = logSinkMark();

    // Act
    h.retryScheduler.fireTimeout();
    await drainTurns();

    // Assert
    const submitted = logRecordsSince(before).filter(
      (record) => record.message === "submitted the shim's own prompt; the main agent answers it in an adopted turn",
    );
    expect(submitted.map((record) => record.context["prompt"])).toEqual([VENDOR_ERROR_RETRY_SOURCE.label]);
  });

  it("accepts a prompt sent to join the retry turn while the retry still runs", async () => {
    // Arrange: the retry was delivered and its turn holds the send slot.
    const h = harness({ drainPrompts: [] });
    await started(h);
    await failedTurn(h, "turn-1", [], OVERLOADED);
    h.retryScheduler.fireTimeout();
    await drainTurns();

    // Act
    const joining = sendJoin(h, "turn-2");

    // Assert
    expect(await settledSoon(joining)).toBe(true);
    expect((await joining).result.case).toBe("success");
  });

  it("sends the prompt that joins the retry turn to the vendor at once", async () => {
    // Arrange
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);
    await failedTurn(h, "turn-1", [], OVERLOADED);
    h.retryScheduler.fireTimeout();
    await drainTurns();

    // Act
    await settledSoon(sendJoin(h, "turn-2"));
    await drainTurns();

    // Assert
    expect(delivered.filter((text) => text === "also this")).toHaveLength(1);
  });

  it("ends the retry chain when a prompt joins the retry turn", async () => {
    // Arrange
    const h = harness({ drainPrompts: [] });
    await started(h);
    await failedTurn(h, "turn-1", [], OVERLOADED);
    h.retryScheduler.fireTimeout();
    await drainTurns();
    const before = logSinkMark();

    // Act
    await settledSoon(sendJoin(h, "turn-2"));

    // Assert
    const record = logRecordsSince(before).find((entry) => entry.message === "a prompt was submitted; the retry chain yields to it");
    expect(record?.context.turn_id).toBe("turn-2");
  });

  it("moves a retry waiting out its interval onto the network latch when the network fault opens", async () => {
    // Arrange: the retry waits out its interval.
    const h = harness();
    await started(h);
    await failedTurn(h, "turn-1", [], OVERLOADED);

    // Act: a request fails below an answer, standing the network fault.
    await h.engine.onSdkMessage(errorResultMessage({ errors: ["TypeError: fetch failed"] }));

    // Assert
    expect([h.retryScheduler.pendingTimeout(), (await replayedSchedule(h))?.stated.case]).toEqual([
      undefined,
      "awaitingNetwork",
    ]);
  });

  it("makes the retry at once when the probe finds the API reachable again", async () => {
    // Arrange: the turn failed below an answer, standing the network fault
    // and its probe loop, which moved the retry onto the latch.
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);
    await failedTurn(h, "turn-1", [], OVERLOADED);
    await h.engine.onSdkMessage(errorResultMessage({ errors: ["TypeError: fetch failed"] }));

    // Act: the API answers the loop's probe.
    h.networkScheduler.fire(0);
    await settledUntil(() => delivered.some(isVendorErrorRetryPrompt));

    // Assert
    expect([delivered.filter(isVendorErrorRetryPrompt).length, h.retryScheduler.pendingTimeout()]).toEqual([1, undefined]);
  });

  const UNREACHABLE = failure({
    case: "apiRequestFailed",
    value: create(conversationv1.ApiRequestFailedSchema, {
      message: "API Error: Can't reach the API server (ENOTFOUND)",
      kind: { case: "unreachable", value: create(conversationv1.ApiUnreachableSchema, { code: "ENOTFOUND" }) },
    }),
  });

  it("schedules no timer after a turn that never reached the API", async () => {
    // Arrange
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);

    // Act
    await failedTurn(h, "turn-1", [], UNREACHABLE);

    // Assert
    expect([h.retryScheduler.pendingTimeout(), delivered.filter(isVendorErrorRetryPrompt).length]).toEqual([undefined, 0]);
  });

  it("states the retry as waiting for the network on the session stream", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    await failedTurn(h, "turn-1", [], UNREACHABLE);

    // Assert
    expect((await replayedSchedule(h))?.stated.case).toBe("awaitingNetwork");
  });

  it("makes the retry that waited for the network once the probe finds the API reachable", async () => {
    // Arrange
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);
    await failedTurn(h, "turn-1", [], UNREACHABLE);

    // Act
    h.networkScheduler.fire(0);
    await settledUntil(() => delivered.some(isVendorErrorRetryPrompt));

    // Assert
    expect(delivered.filter(isVendorErrorRetryPrompt)).toHaveLength(1);
  });

  it("makes the retry that waited for the network once a request reaches the vendor", async () => {
    // Arrange
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);
    await failedTurn(h, "turn-1", [], UNREACHABLE);

    // Act
    await h.engine.onSdkMessage({ type: "stream_event", parent_tool_use_id: "toolu_subagent" } as unknown as SdkMessage);
    await settledUntil(() => delivered.some(isVendorErrorRetryPrompt));

    // Assert
    expect(delivered.filter(isVendorErrorRetryPrompt)).toHaveLength(1);
  });

  it("yields to a prompt submitted before the retry is due", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await failedTurn(h, "turn-1", [], OVERLOADED);

    // Act
    await realPrompt(h, "turn-2");

    // Assert
    expect(h.retryScheduler.pendingTimeout()).toBeUndefined();
  });

  it("does not retry a keep-alive's failed API call", async () => {
    // Arrange
    const h = harness();
    await started(h);
    h.fold.resultFor = () => OVERLOADED;

    // Act
    await keepaliveTurn(h, []);
    await drainTurns();

    // Assert
    expect(h.retryScheduler.pendingTimeout()).toBeUndefined();
  });

  it("waits for the reset its refusing rate-limit event named after a usage limit", async () => {
    // Arrange
    const h = harness({ nowMs: 1_000_100 });
    await started(h);
    const resetsAtS = Math.floor((1_000_100 + 76 * 60_000) / 1_000);
    const query = h.queries.at(-1)?.query;
    if (query === undefined) throw new Error("no query was created");
    query.emit({
      type: "rate_limit_event",
      uuid: "rate-limit-1",
      session_id: "s",
      rate_limit_info: { status: "rejected", rateLimitType: "seven_day", resetsAt: resetsAtS },
    } as unknown as SdkMessage);

    // Act
    await failedTurn(h, "turn-1", [], BLOCKING_LIMIT);

    // Assert
    expect(h.retryScheduler.pendingTimeout()?.delayMs).toBe(resetsAtS * 1_000 - 1_000_100);
  });

  /** The latest vendor-error retry schedule a fresh session watch replays. */
  async function replayedSchedule(h: Harness): Promise<conversationv1.SessionVendorErrorRetry | undefined> {
    const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
    for (let index = 0; index < 16; index++) {
      const step = await stream.next();
      if (step.done === true) return undefined;
      if (step.value.update.case === "vendorErrorRetry") return step.value.update.value;
    }
    return undefined;
  }

  it("states the scheduled retry on the session stream", async () => {
    // Arrange
    const h = harness({ nowMs: 1_000_100 });
    await started(h);

    // Act
    await failedTurn(h, "turn-1", [], OVERLOADED);

    // Assert
    expect((await replayedSchedule(h))?.stated).toEqual({
      case: "scheduled",
      value: create(conversationv1.SessionVendorErrorRetryScheduledSchema, {
        attempt: 1,
        nextAttemptAtMs: BigInt(1_000_100 + VENDOR_ERROR_RETRY_INTERVAL_MS),
        status: "API Error: overloaded",
      }),
    });
  });

  it("retries at once when RetryVendorErrorNow asks", async () => {
    // Arrange
    const delivered: string[] = [];
    const h = harness({ drainPrompts: delivered });
    await started(h);
    await failedTurn(h, "turn-1", [], OVERLOADED);

    // Act
    const response = await h.engine.retryVendorErrorNow(create(shimv1.RetryVendorErrorNowRequestSchema, {}));
    await drainTurns();

    // Assert
    expect({ arm: response.outcome.case, retries: delivered.filter(isVendorErrorRetryPrompt).length }).toEqual({
      arm: "retried",
      retries: 1,
    });
  });

  it("answers nothing_scheduled to RetryVendorErrorNow when no retry is due", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const response = await h.engine.retryVendorErrorNow(create(shimv1.RetryVendorErrorNowRequestSchema, {}));

    // Assert
    expect(response.outcome.case).toBe("nothingScheduled");
  });
});

/**
 * AN AGENT'S PROMPT IS DELIVERED AS ANOTHER SESSION'S MESSAGE (2026-10-20).
 *
 * A StartTurn naming its sender (`sent_by`) pushes the prompt in the vendor's
 * cross-session envelope, marked as a peer message from `zettel:<sender>`
 * declaring the SENDER's class. It is accepted once the vendor queued it and
 * refused when the vendor held it; its turn, which the vendor echoes nothing
 * for, is matched by the vendor's `command_lifecycle` frames.
 */
describe("an agent's prompt delivered as a peer message", () => {
  const modeOf = (arm: "auto" | "bypass"): conversationv1.AgentPermissionMode =>
    create(conversationv1.AgentPermissionModeSchema, { mode: { case: arm, value: {} } as never });
  const SENDER = create(shimv1.StartTurnSentBySchema, { workspaceId: "ws-sender", workspaceName: "parser-fix", permissionMode: modeOf("auto") });

  /** A StartTurn of an agent's prompt from SENTBY, left pending. */
  const agentPrompt = (
    h: Harness,
    turnId: string,
    options: { join?: boolean; sentBy?: shimv1.StartTurnSentBy } = {},
  ): Promise<shimv1.StartTurnResponse> =>
    h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: turnId }),
        said: textSaid("please review the parser"),
        origin: conversationv1.PromptOrigin.AGENT_SENT,
        sentBy: options.sentBy ?? SENDER,
        joinRunningTurn: options.join ?? false,
      }),
    );

  const lifecycle = (state: string, uuid: string): SdkMessage =>
    ({ type: "command_lifecycle", command_uuid: uuid, state, uuid: `lifecycle-${state}`, session_id: "s" }) as unknown as SdkMessage;

  const held = (uuid: string): SdkMessage =>
    ({
      type: "system",
      subtype: "peer_message_hold",
      state: "held",
      message_uuid: uuid,
      lane: "stdin",
      from: "zettel:parser-fix",
      cause: "mode-mismatch",
      uuid: "hold-uuid",
      session_id: "s",
    }) as unknown as SdkMessage;

  /** Wait until the send of `turnId` has reached the vendor's input; answer its client uuid. */
  async function untilSent(sends: SdkUserMessage[], turnId: string): Promise<string> {
    const uuid = promptVendorUuid(turnId);
    for (let attempt = 0; attempt < 50 && !sends.some((send) => send.uuid === uuid); attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }
    if (!sends.some((send) => send.uuid === uuid)) throw new Error(`turn ${turnId}'s send never reached the vendor`);
    return uuid;
  }

  /** An agent's prompt the vendor queued: its StartTurn's answer and its client uuid. */
  async function admitted(
    h: Harness,
    sends: SdkUserMessage[],
    turnId: string,
    options: { join?: boolean; sentBy?: shimv1.StartTurnSentBy } = {},
  ): Promise<{ response: shimv1.StartTurnResponse; uuid: string }> {
    const starting = agentPrompt(h, turnId, options);
    const uuid = await untilSent(sends, turnId);
    await h.engine.onSdkMessage(lifecycle("queued", uuid));
    return { response: await starting, uuid };
  }

  /** Every prompt row written, as [turn, folded_into], in order. */
  const promptRows = (h: Harness): [string, string | undefined][] =>
    [...h.persistence.durable, ...h.persistence.buffered].flatMap((entry) =>
      entry.item.kind === "prompt"
        ? [[entry.item.prompt.id?.value ?? "", entry.item.prompt.foldedInto?.value] as [string, string | undefined]]
        : [],
    );

  it("sends the prompt in the vendor's cross-session envelope", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);

    // Act
    const { uuid } = await admitted(h, sends, "turn-1");

    // Assert
    expect(sends.find((send) => send.uuid === uuid)?.message.content).toBe(
      '<cross-session-message from="zettel:parser-fix" from-name="parser-fix">\nplease review the parser\n</cross-session-message>',
    );
  });

  it("marks the send a peer message from Zettel, declaring the sender's class", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);

    // Act
    const { uuid } = await admitted(h, sends, "turn-1");

    // Assert
    expect(sends.find((send) => send.uuid === uuid)?.origin).toEqual({ kind: "peer", from: "zettel:parser-fix", fromMode: "prompting" });
  });

  it("declares a bypassing sender's own class, never this session's", async () => {
    // Arrange: this session prompts; the sender bypasses.
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    const sentBy = create(shimv1.StartTurnSentBySchema, { workspaceId: "ws-sender", workspaceName: "parser-fix", permissionMode: modeOf("bypass") });

    // Act
    const { uuid } = await admitted(h, sends, "turn-1", { sentBy });

    // Assert
    expect(sends.find((send) => send.uuid === uuid)?.origin).toMatchObject({ fromMode: "bypass" });
  });

  it("sends a user's prompt as before: no envelope, no origin", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);

    // Act
    await realPrompt(h, "turn-1");
    const uuid = await untilSent(sends, "turn-1");

    // Assert
    const send = sends.find((candidate) => candidate.uuid === uuid);
    expect([send?.message.content, send?.origin]).toEqual(["go", undefined]);
  });

  it("accepts the StartTurn once the vendor queued the message", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);

    // Act
    const { response } = await admitted(h, sends, "turn-1");

    // Assert
    expect(response.result.case).toBe("success");
  });

  it("does not answer the StartTurn before the vendor said it queued the message", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);

    // Act
    const starting = agentPrompt(h, "turn-1");
    await untilSent(sends, "turn-1");

    // Assert
    expect(await settledSoon(starting)).toBe(false);
  });

  it("refuses the StartTurn vendor_refused when the vendor held the message, naming why", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    const starting = agentPrompt(h, "turn-1");
    const uuid = await untilSent(sends, "turn-1");

    // Act
    await h.engine.onSdkMessage(held(uuid));

    // Assert
    const response = await starting;
    const failure = response.result.case === "failure" ? response.result.value : undefined;
    expect([failure?.kind.case, /HELD.*permission class is not this session's/.test(failure?.detail ?? "")]).toEqual(["vendorRefused", true]);
  });

  it("frees the send slot after a held message, so the next prompt starts", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    const starting = agentPrompt(h, "turn-1");
    await h.engine.onSdkMessage(held(await untilSent(sends, "turn-1")));
    await starting;

    // Act
    const next = await startDuring(h, "turn-2");

    // Assert
    expect(next.result.case).toBe("success");
  });

  it("refuses a waiting agent's prompt when the query dies", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    const starting = agentPrompt(h, "turn-1");
    await untilSent(sends, "turn-1");

    // Act
    h.queries[0]?.query.end();

    // Assert
    const response = await starting;
    expect(response.result.case === "failure" ? response.result.value.kind.case : "accepted").toBe("vendorRefused");
  });

  it("charges the peer turn's unstamped replies to its own turn, adopting no vendor turn", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    const { uuid } = await admitted(h, sends, "turn-1");
    const mark = h.fold.contexts.length;

    // Act
    await h.engine.onSdkMessage(lifecycle("started", uuid));
    await h.engine.onSdkMessage(assistantMessage("peer-reply"));
    await h.engine.onSdkMessage(resultMessage("peer-result"));

    // Assert
    const adopted = h.persistence.buffered.filter(
      (entry) => entry.item.kind === "prompt" && entry.item.prompt.origin === conversationv1.PromptOrigin.VENDOR_STARTED,
    );
    expect([h.fold.contexts.slice(mark).map((context) => context.turnId?.value), adopted.length]).toEqual([
      ["turn-1", "turn-1", "turn-1"],
      0,
    ]);
  });

  it("closes the peer turn on its unstamped result, freeing the slot", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    const { uuid } = await admitted(h, sends, "turn-1");
    await h.engine.onSdkMessage(lifecycle("started", uuid));
    await h.engine.onSdkMessage(assistantMessage("peer-reply"));

    // Act
    await h.engine.onSdkMessage(resultMessage("peer-result"));

    // Assert
    expect((await startDuring(h, "turn-2")).result.case).toBe("success");
  });

  it("writes a peer join the vendor folded into the running turn as folded into it", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    await realPrompt(h, "turn-1");
    const running = await untilSent(sends, "turn-1");
    await h.engine.onSdkMessage({ ...assistantMessage("turn-1-reply"), user_message_uuid: running, user_message_uuids: [running] } as SdkMessage);
    const { uuid } = await admitted(h, sends, "turn-2", { join: true });

    // Act
    await h.engine.onSdkMessage(lifecycle("started", uuid));

    // Assert
    expect(promptRows(h)).toEqual([
      ["turn-1", undefined],
      ["turn-2", "turn-1"],
    ]);
  });

  it("takes back a peer join the vendor held: it never opens as its own turn", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    await realPrompt(h, "turn-1");
    const running = await untilSent(sends, "turn-1");
    const joining = agentPrompt(h, "turn-2", { join: true });
    await h.engine.onSdkMessage(held(await untilSent(sends, "turn-2")));
    const refused = await joining;

    // Act
    await h.engine.onSdkMessage({ ...resultMessage("turn-1-result"), user_message_uuid: running, user_message_uuids: [running] } as SdkMessage);

    // Assert
    const next = await startDuring(h, "turn-3");
    expect([refused.result.case, next.result.case, promptRows(h)]).toEqual([
      "failure",
      "success",
      [["turn-1", undefined], ["turn-3", undefined]],
    ]);
  });

  it("re-delivers a peer send the refused rewind was carrying still as a peer message", async () => {
    // Arrange: a keep-alive ran, so the agent's prompt rides a rewind.
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    await realTurn(h, "turn-0", [assistantMessage("assistant-uuid")]);
    await keepaliveTurn(h, []);
    const { uuid } = await admitted(h, sends, "turn-1");

    // Act
    await h.engine.onSdkMessage(errorResultMessage({ errors: ["No message found with message.uuid of: assistant-uuid"] }));
    for (let attempt = 0; attempt < 50 && sends.filter((send) => send.uuid === uuid).length < 2; attempt++) {
      await new Promise((resolve) => setImmediate(resolve));
    }

    // Assert
    const deliveries = sends.filter((send) => send.uuid === uuid);
    expect(deliveries.map((send) => send.origin?.kind)).toEqual(["peer", "peer"]);
  });

  /** Every withdrawal stated, as [turn, into]. */
  const withdrawals = (spy: PushSpy): [string, string][] =>
    pushedOfArm(spy, "joinWithdrawn").map((update) =>
      update.update.case === "joinWithdrawn"
        ? [update.update.value.turn?.value ?? "", update.update.value.into?.value ?? ""]
        : ["", ""],
    );

  /**
   * THE INCIDENT'S SHAPE (cee-triage-skill, 2026-11-30): a peer turn-1 the
   * vendor never runs, and the peer prompts sent to join it, queued. Answers
   * each join's client uuid, in order.
   */
  async function unrunPeerTurnWithJoins(h: Harness, sends: SdkUserMessage[], joinTurns: string[]): Promise<string[]> {
    await started(h);
    await admitted(h, sends, "turn-1");
    const uuids: string[] = [];
    for (const turnId of joinTurns) uuids.push((await admitted(h, sends, turnId, { join: true })).uuid);
    return uuids;
  }

  /** The vendor runs the send `uuid` as its own turn: started, one reply, its result. */
  async function vendorRuns(h: Harness, uuid: string, label: string): Promise<void> {
    await h.engine.onSdkMessage(lifecycle("started", uuid));
    await h.engine.onSdkMessage(assistantMessage(`${label}-reply`));
    await h.engine.onSdkMessage(resultMessage(`${label}-result`));
  }

  const killSession = (h: Harness): Promise<shimv1.KillSessionResponse> =>
    h.engine.killSession(create(shimv1.KillSessionRequestSchema, {}));

  it("concludes the slot's peer turn the vendor discarded, freeing the slot", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    const { uuid } = await admitted(h, sends, "turn-1");

    // Act
    await h.engine.onSdkMessage(lifecycle("discarded", uuid));

    // Assert
    expect((await startDuring(h, "turn-2")).result.case).toBe("success");
  });

  it("states a waiting peer join the vendor discarded withdrawn, naming the turn it was to join", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [joined] = await unrunPeerTurnWithJoins(h, sends, ["turn-2"]);
    const pushed = vi.spyOn(h.engine.pushes, "push");

    // Act
    await h.engine.onSdkMessage(lifecycle("discarded", joined ?? ""));

    // Assert
    expect(withdrawals(pushed)).toEqual([["turn-2", "turn-1"]]);
  });

  it("runs no turn for a waiting peer join the vendor discarded once the running turn ends", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    await started(h);
    await realPrompt(h, "turn-1");
    const running = await untilSent(sends, "turn-1");
    const { uuid } = await admitted(h, sends, "turn-2", { join: true });
    await h.engine.onSdkMessage(lifecycle("discarded", uuid));

    // Act
    await h.engine.onSdkMessage({ ...resultMessage("turn-1-result"), user_message_uuid: running, user_message_uuids: [running] } as SdkMessage);

    // Assert
    expect(promptRows(h)).toEqual([["turn-1", undefined]]);
  });

  it("concludes, at ERROR, a peer turn the vendor passed over to run the join behind it", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [joined] = await unrunPeerTurnWithJoins(h, sends, ["turn-2"]);
    const mark = logSinkMark();

    // Act
    await h.engine.onSdkMessage(lifecycle("started", joined ?? ""));

    // Assert
    expect(logRecordsSince(mark).find((record) => record.message.startsWith("the vendor answered a later send"))).toMatchObject({
      level: "error",
      context: { turn_id: "turn-1", answered_turn_id: "turn-2" },
    });
  });

  it("writes the join the vendor ran past an unrun peer turn as its own turn", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [joined] = await unrunPeerTurnWithJoins(h, sends, ["turn-2"]);

    // Act
    await vendorRuns(h, joined ?? "", "turn-2");

    // Assert
    expect(promptRows(h)).toEqual([
      ["turn-1", undefined],
      ["turn-2", undefined],
    ]);
  });

  it("charges the frames of the join the vendor ran past an unrun peer turn to the join's own turn", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [joined] = await unrunPeerTurnWithJoins(h, sends, ["turn-2"]);
    await h.engine.onSdkMessage(lifecycle("started", joined ?? ""));
    const mark = h.fold.contexts.length;

    // Act
    await h.engine.onSdkMessage(assistantMessage("turn-2-reply"));
    await h.engine.onSdkMessage(resultMessage("turn-2-result"));

    // Assert
    expect(h.fold.contexts.slice(mark).map((context) => context.turnId?.value)).toEqual(["turn-2", "turn-2"]);
  });

  it("frees the slot on the result of the join the vendor ran past an unrun peer turn", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [joined] = await unrunPeerTurnWithJoins(h, sends, ["turn-2"]);

    // Act
    await vendorRuns(h, joined ?? "", "turn-2");

    // Assert
    expect((await startDuring(h, "turn-3")).result.case).toBe("success");
  });

  it("stands down on an unforced KillSession once the join the vendor ran past an unrun peer turn ended", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [joined] = await unrunPeerTurnWithJoins(h, sends, ["turn-2"]);
    await vendorRuns(h, joined ?? "", "turn-2");

    // Act
    const response = await killSession(h);

    // Assert
    expect(response.result.case).not.toBe("failure");
  });

  it("runs two joins past an unrun peer turn each as its own turn", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [second, third] = await unrunPeerTurnWithJoins(h, sends, ["turn-2", "turn-3"]);

    // Act
    await vendorRuns(h, second ?? "", "turn-2");
    await vendorRuns(h, third ?? "", "turn-3");

    // Assert
    expect(promptRows(h)).toEqual([
      ["turn-1", undefined],
      ["turn-2", undefined],
      ["turn-3", undefined],
    ]);
  });

  it("stands down on an unforced KillSession once two joins past an unrun peer turn ended", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [second, third] = await unrunPeerTurnWithJoins(h, sends, ["turn-2", "turn-3"]);
    await vendorRuns(h, second ?? "", "turn-2");
    await vendorRuns(h, third ?? "", "turn-3");

    // Act
    const response = await killSession(h);

    // Assert
    expect(response.result.case).not.toBe("failure");
  });

  it("opens the later join the vendor started past an earlier one as its own turn, the earlier one folded into it", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [, third] = await unrunPeerTurnWithJoins(h, sends, ["turn-2", "turn-3"]);

    // Act
    await vendorRuns(h, third ?? "", "turn-3");

    // Assert
    expect(promptRows(h)).toEqual([
      ["turn-1", undefined],
      ["turn-3", undefined],
      ["turn-2", "turn-3"],
    ]);
  });

  it("stands down on an unforced KillSession once a join started past an earlier one ended", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [, third] = await unrunPeerTurnWithJoins(h, sends, ["turn-2", "turn-3"]);
    await vendorRuns(h, third ?? "", "turn-3");

    // Act
    const response = await killSession(h);

    // Assert
    expect(response.result.case).not.toBe("failure");
  });

  /** Kill turn-1, stating the user's interjection as the command. */
  const killFirst = (h: Harness): Promise<shimv1.KillTurnResponse> =>
    h.engine.killTurn(
      create(shimv1.KillTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        commandedBy: create(conversationv1.AgentInterruptedByUserSchema, {
          command: { case: "interjection", value: create(conversationv1.AgentInterruptedByUserInterjectionSchema, {}) },
        }),
      }),
    );

  it("opens a join the vendor started past a stopped turn whose stop result never came ahead of the join's reply", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [joined] = await unrunPeerTurnWithJoins(h, sends, ["turn-2"]);
    await killFirst(h);
    let rowsAtReply: [string, string | undefined][] = [];
    h.fold.entriesFor = (message) => {
      if (message.type === "assistant") rowsAtReply = promptRows(h);
      return [];
    };

    // Act
    await vendorRuns(h, joined ?? "", "turn-2");

    // Assert
    expect(rowsAtReply).toEqual([
      ["turn-1", undefined],
      ["turn-2", undefined],
    ]);
  });

  it("concludes the stopped turn with its interrupted terminal ahead of the join the vendor started past it", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [joined] = await unrunPeerTurnWithJoins(h, sends, ["turn-2"]);
    await killFirst(h);

    // Act
    await vendorRuns(h, joined ?? "", "turn-2");

    // Assert
    const rows = [...h.persistence.durable, ...h.persistence.buffered].flatMap((entry) => {
      if (entry.source.vendorUuid.startsWith("stop-unanswered-")) {
        const frame = entry.item.kind === "frame" ? entry.item.frame : undefined;
        const outcome = frame?.result.case === "success" ? frame.result.value.outcome : undefined;
        const cause = outcome?.case === "interrupted" ? outcome.value.cause : undefined;
        return [`stop-terminal:${entry.turn?.value ?? ""}:${cause?.case === "byUser" ? (cause.value.command.case ?? "") : ""}`];
      }
      return entry.item.kind === "prompt" ? [`prompt:${entry.item.prompt.id?.value ?? ""}`] : [];
    });
    expect(rows).toEqual(["prompt:turn-1", "stop-terminal:turn-1:interjection", "prompt:turn-2"]);
  });

  it("records the stopped turn it concluded past a started join at ERROR with the bound and the reason", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [joined] = await unrunPeerTurnWithJoins(h, sends, ["turn-2"]);
    await killFirst(h);
    const mark = logSinkMark();

    // Act
    await vendorRuns(h, joined ?? "", "turn-2");

    // Assert
    expect(logRecordsSince(mark).find((entry) => entry.message.startsWith("concluded a stopped turn whose stop result the vendor passed over"))).toMatchObject({
      level: "error",
      context: {
        turn_id: "turn-1",
        bound_ms: 200,
        detail: "the vendor started its next command before it answered the stop; the shim concluded the interrupted turn itself",
      },
    });
  });

  it("hands the stopped turn's command to no frame of a join the vendor started past it", async () => {
    // Arrange
    const sends: SdkUserMessage[] = [];
    const h = harness({ drainSends: sends });
    const [joined] = await unrunPeerTurnWithJoins(h, sends, ["turn-2"]);
    await killFirst(h);
    const mark = h.fold.contexts.length;

    // Act
    await vendorRuns(h, joined ?? "", "turn-2");

    // Assert
    expect(h.fold.contexts.slice(mark).map((context) => [context.turnId?.value, context.stopCommand])).toEqual([
      ["turn-2", undefined],
      ["turn-2", undefined],
      ["turn-2", undefined],
    ]);
  });
});

// THE WORKSPACE'S BOOK, NAMED ON EVERY StartSession ANSWER: the daemon records it
// and reads the workspace's history from the store with it, so the cold gate and
// every other refusal name it as a started session does.
describe("StartSession names the workspace's book", () => {
  it("names a started session's main agent", async () => {
    // Arrange
    const h = harness();

    // Act
    const response = await started(h);

    // Assert
    expect(response.book?.value).toBe(freshSessionId((await untilQuery(h, 0)).spec));
  });

  it("names the persisted book on a refusal", async () => {
    // Arrange
    const h = harness({ lockThrows: true });
    persistIdentity(h, "original-session-1");

    // Act
    const response = await h.engine.startSession(freshRequest());

    // Assert
    expect(failureCause(response)).toBe("conversationOwned");
    expect(response.book?.value).toBe("original-session-1");
  });

  it("names no book for a workspace that never settled one", async () => {
    // Arrange
    const h = harness({ lockThrows: true });

    // Act
    const response = await h.engine.startSession(freshRequest());

    // Assert
    expect(response.book).toBeUndefined();
  });
});

describe("ReviseResponse", () => {
  /** The revision request the daemon sends. */
  function revision(instruction = "Revise the response."): shimv1.ReviseResponseRequest {
    return create(shimv1.ReviseResponseRequestSchema, {
      response: create(conversationv1.AgentActivityIdSchema, { value: "msg_1:0" }),
      instruction: textSaid(instruction),
    });
  }

  /** A harness whose SECOND query (the revising side query) answers TEXT. */
  const revising = (text = "1 🔎 revised"): Harness =>
    harness({
      onQueryCreated: (query, _spec, index) => {
        if (index !== 1) return;
        query.emit(initMessage({ model: "claude-sonnet-5" }));
        query.emit({ ...(resultMessage() as object), result: text } as never);
      },
    });

  /** The session's vendor id, as StartSession answered it. */
  function vendorSessionIdOf(response: shimv1.StartSessionResponse): string {
    if (response.result.case !== "success") throw new Error("the session did not start");
    return response.result.value.session?.vendorSessionId ?? "";
  }

  it("refuses no_session, creating no query, before a session starts", async () => {
    // Arrange
    const h = revising();

    // Act
    const answered = await h.engine.reviseResponse(revision());

    // Assert
    expect(answered.result).toMatchObject({ case: "error", value: { cause: { case: "noSession" } } });
    expect(h.queries).toEqual([]);
  });

  it("revises on an ephemeral fork of the session that takes no tools", async () => {
    // Arrange
    const h = revising();
    const vendorSessionId = vendorSessionIdOf(await started(h));

    // Act
    await h.engine.reviseResponse(revision());

    // Assert
    const spec = h.queries[1]?.spec;
    expect(spec?.binding).toEqual({ kind: "ephemeral_fork", parentSessionId: vendorSessionId });
    expect(spec?.permissionMode).toBe("plan");
    expect(await spec?.canUseTool("Bash", {}, { signal: new AbortController().signal } as never)).toMatchObject({ behavior: "deny" });
  });

  it("forks the whole live conversation when no turn has concluded", async () => {
    // Arrange
    const h = revising();
    await started(h);

    // Act
    await h.engine.reviseResponse(revision());

    // Assert
    expect(h.queries[1]?.spec.resumeSessionAt).toBeUndefined();
  });

  it("forks through the newest concluded turn's final record", async () => {
    // Arrange
    const h = revising();
    const vendorSessionId = vendorSessionIdOf(await started(h));
    await h.engine.startTurn(
      create(shimv1.StartTurnRequestSchema, {
        turn: create(conversationv1.TurnIdSchema, { value: "turn-1" }),
        said: textSaid("go"),
        origin: conversationv1.PromptOrigin.USER_SENT,
      }),
    );
    await h.engine.onSdkMessage(answering(h, assistantMessage("00000000-0000-4000-8000-0000000000a1")));
    h.queries[0]?.query.emit(answering(h, resultMessage()));
    await new Promise((resolve) => setImmediate(resolve));
    writeTranscript(h.configDir, h.cwd, vendorSessionId, [
      { type: "user", uuid: "00000000-0000-4000-8000-0000000000a0" },
      { type: "assistant", uuid: "00000000-0000-4000-8000-0000000000a1" },
    ]);

    // Act
    await h.engine.reviseResponse(revision());

    // Assert
    expect(h.queries[1]?.spec.resumeSessionAt).toBe("00000000-0000-4000-8000-0000000000a1");
  });

  it("writes the revision as a page line of the main agent's book, stamped with no turn", async () => {
    // Arrange
    const h = revising("1 🔎 the revised tree");
    await started(h);
    const before = h.persistence.durable.length + h.persistence.buffered.length;

    // Act
    const answered = await h.engine.reviseResponse(revision());

    // Assert
    expect(answered.result).toMatchObject({ case: "success", value: { model: "claude-sonnet-5" } });
    const written = [...h.persistence.durable, ...h.persistence.buffered].slice(before);
    const line = written.find((entry) => entry.source.discriminator === "agent_frame.update.response_revision");
    expect(line?.turn).toBeUndefined();
    const frame = line?.item.kind === "frame" ? line.item.frame : undefined;
    const update = frame?.result.case === "update" ? frame.result.value.update : undefined;
    expect(update?.case).toBe("responseRevision");
    expect(update?.case === "responseRevision" ? update.value.prose?.markdown : "").toBe("1 🔎 the revised tree");
  });
});

/** A Remote Control request, ON under the workspace's name unless stated otherwise. */
function remoteControlRequest(
  fields: { enabled?: boolean; name?: string; reattachBridgeSessionId?: string } = {},
): shimv1.SetSessionRemoteControlRequest {
  return create(shimv1.SetSessionRemoteControlRequestSchema, { enabled: true, name: "parser-fix", ...fields });
}

/** The success arm of a SetSessionRemoteControl answer, or the failure's cause. */
function remoteControlAnswer(response: shimv1.SetSessionRemoteControlResponse): unknown {
  return response.result.case === "success"
    ? { enabled: response.result.value.enabled, bridgeSessionId: response.result.value.bridgeSessionId }
    : response.result.case === "failure"
      ? response.result.value.cause.case
      : "unset";
}

describe("auto-compaction", () => {
  /** The wire form of SETTING. */
  function autoCompactionOf(setting: "on" | "off"): shimv1.SessionProfileAgentAutoCompaction {
    return create(shimv1.SessionProfileAgentAutoCompactionSchema, {
      setting:
        setting === "on"
          ? { case: "on", value: create(shimv1.SessionProfileAgentAutoCompactionOnSchema, {}) }
          : { case: "off", value: create(shimv1.SessionProfileAgentAutoCompactionOffSchema, {}) },
    });
  }

  /** A fresh start whose agent profile states SETTING, or none. */
  function freshRequestWith(setting?: "on" | "off"): shimv1.StartSessionRequest {
    const request = freshRequest();
    if (request.profile?.kind.case !== "agent") throw new Error("the fresh request carries no agent profile");
    if (setting !== undefined) request.profile.kind.value.autoCompaction = autoCompactionOf(setting);
    return request;
  }

  /** Start H's session from REQUEST, settling its start on the first query's init. */
  async function startedFrom(h: Harness, request: shimv1.StartSessionRequest): Promise<void> {
    const pending = h.engine.startSession(request);
    const first = await untilQuery(h, 0);
    first.query.emit(initMessage({ sessionId: freshSessionId(first.spec) }));
    await pending;
  }

  /** The SetSessionAutoCompaction request for SETTING. */
  function autoCompactionRequest(setting: "on" | "off"): shimv1.SetSessionAutoCompactionRequest {
    return create(shimv1.SetSessionAutoCompactionRequestSchema, { autoCompaction: autoCompactionOf(setting) });
  }

  /** A harness whose SECOND query (a revision's side query) answers at once. */
  const revising = (): Harness =>
    harness({
      onQueryCreated: (query, _spec, index) => {
        if (index !== 1) return;
        query.emit(initMessage({ model: "claude-sonnet-5" }));
        query.emit({ ...(resultMessage() as object), result: "revised" } as never);
      },
    });

  /** A revision of the session's one response, which opens a second query. */
  function revision(): shimv1.ReviseResponseRequest {
    return create(shimv1.ReviseResponseRequestSchema, {
      response: create(conversationv1.AgentActivityIdSchema, { value: "msg_1:0" }),
      instruction: textSaid("Revise the response."),
    });
  }

  describe("at session start", () => {
    it.each([
      { name: "off when the profile states off", setting: "off" as const, want: "off" },
      { name: "on when the profile states on", setting: "on" as const, want: "on" },
      { name: "on when the profile states none", setting: undefined, want: "on" },
    ])("opens the session's query $name", async ({ setting, want }) => {
      // Arrange
      const h = harness();

      // Act
      await startedFrom(h, freshRequestWith(setting));

      // Assert
      expect(h.queries[0]?.spec.autoCompaction).toBe(want);
    });

    it("opens every later query of the session under the profile's setting", async () => {
      // Arrange
      const h = revising();
      await startedFrom(h, freshRequestWith("off"));

      // Act
      await h.engine.reviseResponse(revision());

      // Assert
      expect(h.queries[1]?.spec.autoCompaction).toBe("off");
    });
  });

  describe("SetSessionAutoCompaction", () => {
    it("answers no_session before any session was started, asking the vendor nothing", async () => {
      // Arrange
      const h = harness();

      // Act
      const response = await h.engine.setSessionAutoCompaction(autoCompactionRequest("off"));

      // Assert
      expect({ cause: response.result.case === "failure" ? response.result.value.cause.case : response.result.case, queries: h.queries.length }).toEqual({
        cause: "noSession",
        queries: 0,
      });
    });

    it("applies the setting at once through the live query's flag layer", async () => {
      // Arrange
      const h = harness();
      await started(h);

      // Act
      await h.engine.setSessionAutoCompaction(autoCompactionRequest("off"));

      // Assert
      expect(h.queries[0]?.query.calls).toContain("applyFlagSettings:autoCompactEnabled=false");
    });

    it("turns the vendor's own compaction back on", async () => {
      // Arrange
      const h = harness();
      await startedFrom(h, freshRequestWith("off"));

      // Act
      await h.engine.setSessionAutoCompaction(autoCompactionRequest("on"));

      // Assert
      expect(h.queries[0]?.query.calls).toContain("applyFlagSettings:autoCompactEnabled=true");
    });

    it("answers success echoing the setting applied", async () => {
      // Arrange
      const h = harness();
      await started(h);

      // Act
      const response = await h.engine.setSessionAutoCompaction(autoCompactionRequest("off"));

      // Assert
      expect(response.result.case === "success" ? response.result.value.autoCompaction?.setting.case : response.result.case).toBe("off");
    });

    it("records the change", async () => {
      // Arrange
      const h = harness();
      await started(h);
      const before = logSinkMark();

      // Act
      await h.engine.setSessionAutoCompaction(autoCompactionRequest("off"));

      // Assert
      expect(logContextFor(before, "changed the session's auto-compaction")?.auto_compaction).toBe("off");
    });

    it("holds the setting for every query the session opens afterwards", async () => {
      // Arrange
      const h = revising();
      await started(h);
      await h.engine.setSessionAutoCompaction(autoCompactionRequest("off"));

      // Act
      await h.engine.reviseResponse(revision());

      // Assert
      expect(h.queries[1]?.spec.autoCompaction).toBe("off");
    });

    it("answers vendor_refused carrying the vendor's words when the vendor refuses", async () => {
      // Arrange
      const h = harness({
        onQueryCreated: (query) => {
          query.applyFlagSettingsRejects = new Error("flag layer closed");
        },
      });
      await started(h);

      // Act
      const response = await h.engine.setSessionAutoCompaction(autoCompactionRequest("off"));

      // Assert
      expect(response.result.case === "failure" ? { cause: response.result.value.cause.case, detail: response.result.value.detail } : response.result.case).toEqual({
        cause: "vendorRefused",
        detail: "flag layer closed",
      });
    });

    it("records the vendor's refusal at info with its cause", async () => {
      // Arrange
      const h = harness({
        onQueryCreated: (query) => {
          query.applyFlagSettingsRejects = new Error("flag layer closed");
        },
      });
      await started(h);
      const before = logSinkMark();

      // Act
      await h.engine.setSessionAutoCompaction(autoCompactionRequest("off"));

      // Assert
      expect({
        level: logLevelFor(before, "the vendor refused the auto-compaction change"),
        cause: logContextFor(before, "the vendor refused the auto-compaction change")?.cause,
      }).toEqual({ level: "info", cause: "flag layer closed" });
    });

    it("answers no_session once the session's vendor query died", async () => {
      // Arrange
      const h = harness();
      await started(h);
      h.queries[0]?.query.end();
      await drainTurns();

      // Act
      const response = await h.engine.setSessionAutoCompaction(autoCompactionRequest("off"));

      // Assert
      expect(response.result.case === "failure" ? response.result.value.cause.case : response.result.case).toBe("noSession");
    });

    it("records that a setting with no live query waits for the next one", async () => {
      // Arrange
      const h = harness();
      await started(h);
      h.queries[0]?.query.end();
      await drainTurns();
      const before = logSinkMark();

      // Act
      await h.engine.setSessionAutoCompaction(autoCompactionRequest("off"));

      // Assert
      expect(logContextFor(before, "SetSessionAutoCompaction found no live vendor query")?.auto_compaction).toBe("off");
    });
  });
});

describe("SetSessionRemoteControl", () => {
  it("answers no_session before any session was started", async () => {
    // Arrange
    const h = harness();

    // Act
    const response = await h.engine.setSessionRemoteControl(remoteControlRequest());

    // Assert
    expect(remoteControlAnswer(response)).toBe("noSession");
  });

  it("answers no_session once the session's vendor query died", async () => {
    // Arrange
    const h = harness();
    await started(h);
    h.queries[0]?.query.end();
    await drainTurns();

    // Act
    const response = await h.engine.setSessionRemoteControl(remoteControlRequest());

    // Assert
    expect(remoteControlAnswer(response)).toBe("noSession");
  });

  it("turns the bridge on the live vendor query under the session's name, kept on the vendor's exit", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    await h.engine.setSessionRemoteControl(remoteControlRequest());

    // Assert
    expect(h.queries[0]?.query.remoteControlCalls).toEqual([
      { enabled: true, name: "parser-fix", options: { keepSessionOnExit: true } },
    ]);
  });

  it("needs no prompt first: the session's vendor process is already up", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const response = await h.engine.setSessionRemoteControl(remoteControlRequest());

    // Assert
    expect([remoteControlAnswer(response), h.queries.length]).toEqual([{ enabled: true, bridgeSessionId: "bridge-1" }, 1]);
  });

  it("re-binds the bridge session a previous shim answered", async () => {
    // Arrange
    const h = harness();
    await started(h);

    // Act
    const response = await h.engine.setSessionRemoteControl(remoteControlRequest({ reattachBridgeSessionId: "session_prev" }));

    // Assert
    expect([remoteControlAnswer(response), h.queries[0]?.query.remoteControlCalls[0]?.options?.reattachSessionId]).toEqual([
      { enabled: true, bridgeSessionId: "session_prev" },
      "session_prev",
    ]);
  });

  it("answers vendor_refused, with the vendor's words, when the vendor refuses", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const query = h.queries[0]?.query;
    if (query !== undefined) query.enableRemoteControlRejects = new Error("Remote Control is disabled by policy");

    // Act
    const response = await h.engine.setSessionRemoteControl(remoteControlRequest());

    // Assert
    expect([
      remoteControlAnswer(response),
      response.result.case === "failure" ? response.result.value.detail : "",
    ]).toEqual(["vendorRefused", "Remote Control is disabled by policy"]);
  });

  it("turns the bridge off through the vendor and answers it off with no session id", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.setSessionRemoteControl(remoteControlRequest());

    // Act
    const response = await h.engine.setSessionRemoteControl(remoteControlRequest({ enabled: false, name: "" }));

    // Assert
    expect([remoteControlAnswer(response), h.queries[0]?.query.remoteControlCalls.at(-1)]).toEqual([
      { enabled: false, bridgeSessionId: "" },
      { enabled: false },
    ]);
  });

  describe("on every vendor process the session opens afterwards", () => {
    /** A user prompt record of `turn`, chained under `parent`. */
    const promptLine = (turn: string, parent: string | null): Record<string, unknown> => ({
      type: "user",
      uuid: promptVendorUuid(turn),
      parentUuid: parent,
      message: { role: "user", content: `prompt of ${turn}` },
    });
    const answerLine = (uuid: string, parent: string): Record<string, unknown> => ({
      type: "assistant",
      uuid,
      parentUuid: parent,
      message: { role: "assistant", content: [{ type: "text", text: "ok" }] },
    });

    /** A started session with three turns on disk, rolled back to turn-1 so its query is replaced. */
    async function rolledBack(
      options: Parameters<typeof harness>[0] = {},
      bridge?: shimv1.SetSessionRemoteControlRequest,
      arrange?: (h: Harness) => Promise<void>,
    ): Promise<Harness> {
      const h = harness(options);
      await started(h);
      await arrange?.(h);
      writeTranscript(h.configDir, h.cwd, freshSessionId((await untilQuery(h, 0)).spec), [
        promptLine("turn-0", null),
        answerLine("a0", promptVendorUuid("turn-0")),
        promptLine("turn-1", "a0"),
        answerLine("a1", promptVendorUuid("turn-1")),
      ]);
      if (bridge !== undefined) await h.engine.setSessionRemoteControl(bridge);
      const stream = h.engine.pushes.subscribe()[Symbol.asyncIterator]();
      try {
        const response = await h.engine.rollBackSession(rollBackSessionRequestFor("turn-1", ["turn-1"]));
        if (response.result.case !== "success") throw new Error("the rollback was refused");
        for (;;) {
          const next = await stream.next();
          if (next.done === true) throw new Error("the session's pushes ended before the rollback settled");
          if (next.value.update.case === "rollbackSettled") break;
        }
      } finally {
        await stream.return?.();
      }
      await drainTurns();
      return h;
    }

    it("puts the bridge back on the replacement query, re-binding the latest bridge session, kept on exit", async () => {
      // Arrange, Act
      const h = await rolledBack({}, remoteControlRequest({ reattachBridgeSessionId: "session_prev" }));

      // Assert
      expect(h.queries[1]?.query.remoteControlCalls).toEqual([
        { enabled: true, name: "parser-fix", options: { keepSessionOnExit: true, reattachSessionId: "session_prev" } },
      ]);
    });

    it("asks nothing of the replacement query while the bridge is off", async () => {
      // Arrange, Act
      const h = await rolledBack();

      // Assert
      expect(h.queries[1]?.query.remoteControlCalls).toEqual([]);
    });

    it("asks nothing of the replacement query once the bridge was turned off", async () => {
      // Arrange
      const h = harness();
      await started(h);
      await h.engine.setSessionRemoteControl(remoteControlRequest());

      // Act
      await h.engine.setSessionRemoteControl(remoteControlRequest({ enabled: false, name: "" }));
      const replaced = await rolledBack();

      // Assert
      expect(replaced.queries[1]?.query.remoteControlCalls).toEqual([]);
    });

    it("states the vendor-remote-control fault when the replacement query refuses the bridge", async () => {
      // Arrange
      const h = await rolledBack(
        {
          onQueryCreated: (query, _spec, index) => {
            if (index === 1) query.enableRemoteControlRejects = new Error("the bridge failed to connect");
          },
        },
        remoteControlRequest(),
      );

      // Act
      const faults = h.engine.pushes.diagnostics();

      // Assert
      expect(
        faults.update.case === "diagnostics" && faults.update.value.health.case === "unhealthy"
          ? faults.update.value.health.value.faults.map((fault) => [fault.component, fault.detail])
          : [],
      ).toContainEqual(["vendor-remote-control", "the bridge failed to connect"]);
    });

    describe("when the network refused the bridge", () => {
      const RECONNECT = "Couldn't reconnect to your Remote Control session. Retry, or start a fresh session without --resume.";
      const OWED = "the vendor could not put the Remote Control bridge back while the API is unreachable; it is asked again once the network is restored";
      const ASKED_AGAIN = "the network is restored; the Remote Control bridge it refused is asked for again";

      /** The components of every fault the session's diagnostics state. */
      function faultComponents(h: Harness): string[] {
        const update = h.engine.pushes.diagnostics().update;
        return update.case === "diagnostics" && update.value.health.case === "unhealthy"
          ? update.value.health.value.faults.map((fault) => fault.component)
          : [];
      }

      /** The replacement query's bridge calls. */
      const calls = (h: Harness): number => h.queries[1]?.query.remoteControlCalls.length ?? 0;

      /** A rollback whose replacement query refuses the bridge while the API cannot be reached. */
      async function owed(arrange?: (h: Harness) => Promise<void>): Promise<Harness> {
        const h = await rolledBack(
          {
            onQueryCreated: (query, _spec, index) => {
              if (index === 1) query.enableRemoteControlRejects = new Error(RECONNECT);
            },
          },
          remoteControlRequest(),
          async (h) => {
            h.probe.reachable = false;
            await arrange?.(h);
          },
        );
        await settledUntil(() => faultComponents(h).includes("network"));
        return h;
      }

      /** The network comes back: the API answers the probe loop's next beat. */
      async function restored(h: Harness): Promise<void> {
        const query = h.queries[1]?.query;
        if (query !== undefined) query.enableRemoteControlRejects = undefined;
        h.probe.reachable = true;
        h.networkScheduler.fire(0);
        await settledUntil(() => !faultComponents(h).includes("network"));
        await drainTurns();
      }

      it("stands the network fault when the probe the refusal asks cannot reach the API", async () => {
        // Arrange, Act
        const h = await owed();

        // Assert
        expect(faultComponents(h)).toContain("network");
      });

      it("states no remote-control fault for a refusal the network caused", async () => {
        // Arrange, Act
        const h = await owed();

        // Assert
        expect(faultComponents(h)).not.toContain("vendor-remote-control");
      });

      it("records the owed bridge at INFO with the vendor's words", async () => {
        // Arrange
        const mark = logSinkMark();

        // Act
        await owed();

        // Assert
        const record = logRecordsSince(mark).find((entry) => entry.message === OWED);
        expect([record?.level, record?.context?.cause]).toEqual(["info", RECONNECT]);
      });

      it("asks the probe nothing when the network fault already stands", async () => {
        // Arrange: a request failed below an answer before the replacement opened.
        const h = await owed(async (h) => {
          h.probe.reachable = true;
          await h.engine.onSdkMessage(errorResultMessage({ errors: ["TypeError: fetch failed"] }));
          h.probe.calls = 0;
        });

        // Act
        await drainTurns();

        // Assert
        expect([h.probe.calls, faultComponents(h).includes("vendor-remote-control")]).toEqual([0, false]);
      });

      it("puts the bridge back on the same query once the probe finds the API again", async () => {
        // Arrange
        const h = await owed();

        // Act
        await restored(h);

        // Assert
        expect(h.queries[1]?.query.remoteControlCalls.map((call) => call.options?.reattachSessionId)).toEqual([
          "bridge-1",
          "bridge-1",
        ]);
      });

      it("logs the restoration's ask for the owed bridge", async () => {
        // Arrange
        const h = await owed();
        const mark = logSinkMark();

        // Act
        await restored(h);

        // Assert
        expect(logRecordsSince(mark).find((entry) => entry.message === ASKED_AGAIN)?.context?.why).toBe(
          "the API answered the reachability probe",
        );
      });

      it("puts the bridge back once a request reaches the vendor", async () => {
        // Arrange
        const h = await owed();
        const query = h.queries[1]?.query;
        if (query !== undefined) query.enableRemoteControlRejects = undefined;

        // Act
        await h.engine.onSdkMessage({ type: "stream_event", event: { type: "ping" } } as unknown as SdkMessage);
        await settledUntil(() => calls(h) === 2);

        // Assert
        expect(calls(h)).toBe(2);
      });

      it("asks for the owed bridge only once", async () => {
        // Arrange
        const h = await owed();
        await restored(h);

        // Act: another request reaches the vendor.
        await h.engine.onSdkMessage({ type: "stream_event", event: { type: "ping" } } as unknown as SdkMessage);
        await drainTurns();

        // Assert
        expect(calls(h)).toBe(2);
      });

      it("asks nothing again once SetSessionRemoteControl put the bridge in force", async () => {
        // Arrange
        const h = await owed();
        const query = h.queries[1]?.query;
        if (query !== undefined) query.enableRemoteControlRejects = undefined;
        await h.engine.setSessionRemoteControl(remoteControlRequest());

        // Act
        await restored(h);

        // Assert
        expect(calls(h)).toBe(2);
      });

      it("states the remote-control fault when the vendor refuses the bridge again after the restoration", async () => {
        // Arrange
        const h = await owed();
        h.probe.reachable = true;
        h.networkScheduler.fire(0);
        await settledUntil(() => !faultComponents(h).includes("network"));

        // Act
        await settledUntil(() => faultComponents(h).includes("vendor-remote-control"));

        // Assert
        expect([calls(h), faultComponents(h)]).toEqual([2, ["vendor-remote-control"]]);
      });

      it("states the remote-control fault and logs the probe's defect when the probe throws", async () => {
        // Arrange
        const mark = logSinkMark();

        // Act
        const h = await rolledBack(
          {
            onQueryCreated: (query, _spec, index) => {
              if (index === 1) query.enableRemoteControlRejects = new Error(RECONNECT);
            },
          },
          remoteControlRequest(),
          (h) => {
            h.probe.throws = new Error("probe defect");
            return Promise.resolve();
          },
        );
        await settledUntil(() => faultComponents(h).includes("vendor-remote-control"));

        // Assert
        expect([
          faultComponents(h),
          logRecordsSince(mark).find((entry) => entry.message.startsWith("the reachability probe threw instead of answering whether"))
            ?.context?.cause,
        ]).toEqual([["vendor-remote-control"], "probe defect"]);
      });
    });
  });
});

describe("the vendor's echoes of user messages", () => {
  /** The vendor's echo of a user message, under `uuid`. */
  const echo = (uuid: string, fields: Record<string, unknown> = {}): SdkMessage =>
    ({
      type: "user",
      message: { role: "user", content: "go" },
      parent_tool_use_id: null,
      uuid,
      session_id: "s",
      isReplay: true,
      ...fields,
    }) as never;

  it("asks for echoes on every agent session's own query", async () => {
    // Arrange
    const h = harness();

    // Act
    await started(h);

    // Assert
    expect(h.queries[0]?.spec.replayUserMessages).toBe(true);
  });

  it("asks for no echoes on a chat session's query", async () => {
    // Arrange
    const h = harness();
    const request = freshRequest();
    request.profile = create(shimv1.SessionProfileSchema, {
      kind: { case: "chat", value: { systemPrompt: { text: "Answer questions." } } },
    });

    // Act
    const pending = h.engine.startSession(request);
    const first = await untilQuery(h, 0);
    first.query.emit(initMessage({ sessionId: freshSessionId(first.spec) }));
    await pending;

    // Assert
    expect(first.spec.replayUserMessages).toBeUndefined();
  });

  it("drops the echo of the shim's own prompt before the fold or the store sees it", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    const seen = h.fold.seen.length;
    const written = h.persistence.buffered.length;

    // Act
    await h.engine.onSdkMessage(echo(h.minted.at(-1) ?? ""));

    // Assert
    expect([h.fold.seen.length, h.persistence.buffered.length]).toEqual([seen, written]);
  });

  it("leaves the shim's own turn exactly as it was after the echo of its prompt", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await h.engine.onSdkMessage(echo(h.minted.at(-1) ?? ""));

    // Act
    await h.engine.onSdkMessage(answering(h, assistantMessage("00000000-0000-4000-8000-0000000000a1")));

    // Assert
    expect(h.fold.contexts.at(-1)?.turnId?.value).toBe("turn-1");
  });

  it("drops a foreign echo that is no person's prompt, leaving the next vendor turn vendor-started", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.onSdkMessage(echo("00000000-0000-4000-8000-0000000000ee", { origin: { kind: "task-notification" } }));

    // Act
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000a1"));

    // Assert
    expect(
      h.persistence.buffered.flatMap((entry) => (entry.item.kind === "prompt" ? [entry.item.prompt.origin] : [])),
    ).toEqual([conversationv1.PromptOrigin.VENDOR_STARTED]);
  });
});

/** The uuid a prompt typed on claude.ai runs under, in these tests. */
const REMOTE = "00000000-0000-4000-8000-0000000000re";

/** A prompt typed on claude.ai under a uuid of the vendor's own hex shape. */
const REMOTE_HEX = "00000000-0000-4000-8000-00000000c1a1";

/** The vendor's echo of a prompt typed on claude.ai, under `uuid`. */
const remoteEcho = (text: string, uuid = REMOTE): SdkMessage =>
  ({
    type: "user",
    message: { role: "user", content: text },
    parent_tool_use_id: null,
    uuid,
    session_id: "s",
    isReplay: true,
    origin: { kind: "human" },
  }) as never;

describe("a prompt typed on claude.ai", () => {

  /** A reply stamped as answering `uuid`. */
  const stampedBy = (message: SdkMessage, uuid: string): SdkMessage =>
    ({ ...message, user_message_uuid: uuid, user_message_uuids: [uuid] }) as SdkMessage;

  /** Every prompt row written, as origin, text, and the turn it folded into. */
  const prompts = (h: Harness): { origin: conversationv1.PromptOrigin; said: string; foldedInto?: string }[] =>
    h.persistence.buffered.flatMap((entry) => {
      if (entry.item.kind !== "prompt") return [];
      const prompt = entry.item.prompt;
      const block = prompt.said?.content?.blocks[0]?.block;
      return [
        {
          origin: prompt.origin,
          said: block?.case === "text" ? block.value.text : "",
          ...(prompt.foldedInto === undefined ? {} : { foldedInto: prompt.foldedInto.value }),
        },
      ];
    });

  /** A started session with its bridge on. */
  async function bridged(): Promise<Harness> {
    const h = harness();
    await started(h);
    await h.engine.setSessionRemoteControl(remoteControlRequest());
    return h;
  }

  it("adopts the turn it starts as REMOTE_CONTROL, saying what was typed, when its first reply is unstamped", async () => {
    // Arrange
    const h = await bridged();
    await h.engine.onSdkMessage(remoteEcho("What changed since I left?"));

    // Act
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000a1"));

    // Assert
    expect(prompts(h)).toEqual([{ origin: conversationv1.PromptOrigin.REMOTE_CONTROL, said: "What changed since I left?" }]);
  });

  it("adopts the turn it starts as REMOTE_CONTROL when its first reply is stamped with its uuid", async () => {
    // Arrange
    const h = await bridged();
    await h.engine.onSdkMessage(remoteEcho("run the tests"));

    // Act
    await h.engine.onSdkMessage(stampedBy(assistantMessage("00000000-0000-4000-8000-0000000000a1"), REMOTE));

    // Assert
    expect(prompts(h)).toEqual([{ origin: conversationv1.PromptOrigin.REMOTE_CONTROL, said: "run the tests" }]);
  });

  it("records no unknown echo for a reply stamped with its uuid", async () => {
    // Arrange
    const h = await bridged();
    await h.engine.onSdkMessage(remoteEcho("run the tests"));
    const mark = logSinkMark();

    // Act
    await h.engine.onSdkMessage(stampedBy(assistantMessage("00000000-0000-4000-8000-0000000000a1"), REMOTE));

    // Assert
    expect(logRecordsSince(mark).filter((record) => record.level === "error")).toEqual([]);
  });

  it("writes no row of its own until its turn's first reply", async () => {
    // Arrange
    const h = await bridged();
    const written = h.persistence.buffered.length;

    // Act
    await h.engine.onSdkMessage(remoteEcho("run the tests"));

    // Assert
    expect(h.persistence.buffered.length).toBe(written);
  });

  it("closes its adopted turn on the turn's result, so the next StartTurn is accepted", async () => {
    // Arrange
    const h = await bridged();
    await h.engine.onSdkMessage(remoteEcho("run the tests"));
    await h.engine.onSdkMessage(stampedBy(assistantMessage("00000000-0000-4000-8000-0000000000a1"), REMOTE));
    await h.engine.onSdkMessage(stampedBy(resultMessage(), REMOTE));

    // Act
    const response = await startDuring(h, "turn-2");

    // Assert
    expect(response.result.case).toBe("success");
  });

  it("charges its turn's rows to the turn it adopted", async () => {
    // Arrange
    const h = await bridged();
    await h.engine.onSdkMessage(remoteEcho("run the tests"));

    // Act
    await h.engine.onSdkMessage(stampedBy(assistantMessage("00000000-0000-4000-8000-0000000000a1"), REMOTE));

    // Assert
    const adoptedId = h.persistence.buffered.find((entry) => entry.item.kind === "prompt")?.turn?.value;
    expect(h.fold.contexts.at(-1)?.turnId?.value).toBe(adoptedId);
  });

  it("is folded into the shim's own turn when it arrives while that turn runs", async () => {
    // Arrange
    const h = await bridged();
    await realPrompt(h, "turn-1");
    await h.engine.onSdkMessage(answering(h, assistantMessage("00000000-0000-4000-8000-0000000000a1")));

    // Act
    await h.engine.onSdkMessage(remoteEcho("also check the docs"));

    // Assert
    expect(prompts(h).filter((prompt) => prompt.origin === conversationv1.PromptOrigin.REMOTE_CONTROL)).toEqual([
      { origin: conversationv1.PromptOrigin.REMOTE_CONTROL, said: "also check the docs", foldedInto: "turn-1" },
    ]);
  });

  it("opens no turn when folded into the shim's own turn", async () => {
    // Arrange
    const h = await bridged();
    await realPrompt(h, "turn-1");
    await h.engine.onSdkMessage(answering(h, assistantMessage("00000000-0000-4000-8000-0000000000a1")));
    await h.engine.onSdkMessage(remoteEcho("also check the docs"));

    // Act
    await h.engine.onSdkMessage(answering(h, assistantMessage("00000000-0000-4000-8000-0000000000a2")));

    // Assert
    expect([h.fold.contexts.at(-1)?.turnId?.value, prompts(h).some((prompt) => prompt.origin === conversationv1.PromptOrigin.VENDOR_STARTED)]).toEqual([
      "turn-1",
      false,
    ]);
  });

  it("is folded into the shim's own turn when the vendor merged it with a send whose first reply follows", async () => {
    // Arrange
    const h = await bridged();
    await realPrompt(h, "turn-1");
    await h.engine.onSdkMessage(remoteEcho("and the docs"));

    // Act
    await h.engine.onSdkMessage(answering(h, assistantMessage("00000000-0000-4000-8000-0000000000a1")));

    // Assert
    expect(prompts(h).filter((prompt) => prompt.origin === conversationv1.PromptOrigin.REMOTE_CONTROL)).toEqual([
      { origin: conversationv1.PromptOrigin.REMOTE_CONTROL, said: "and the docs", foldedInto: "turn-1" },
    ]);
  });

  it("is folded into a remote turn already running", async () => {
    // Arrange
    const h = await bridged();
    await h.engine.onSdkMessage(remoteEcho("first"));
    await h.engine.onSdkMessage(stampedBy(assistantMessage("00000000-0000-4000-8000-0000000000a1"), REMOTE));
    const adoptedId = h.persistence.buffered.find((entry) => entry.item.kind === "prompt")?.turn?.value;

    // Act
    await h.engine.onSdkMessage(remoteEcho("second", "00000000-0000-4000-8000-0000000000r2"));

    // Assert
    expect(prompts(h).at(-1)).toEqual({ origin: conversationv1.PromptOrigin.REMOTE_CONTROL, said: "second", foldedInto: adoptedId });
  });

  it("folds a second prompt the vendor merged into the turn the first one opened", async () => {
    // Arrange
    const h = await bridged();
    await h.engine.onSdkMessage(remoteEcho("first"));
    await h.engine.onSdkMessage(remoteEcho("second", "00000000-0000-4000-8000-0000000000r2"));

    // Act
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000a1"));

    // Assert
    const adoptedId = h.persistence.buffered.find((entry) => entry.item.kind === "prompt")?.turn?.value;
    expect(prompts(h)).toEqual([
      { origin: conversationv1.PromptOrigin.REMOTE_CONTROL, said: "first" },
      { origin: conversationv1.PromptOrigin.REMOTE_CONTROL, said: "second", foldedInto: adoptedId },
    ]);
  });

  it("runs the turn it starts under its own record's uuid, the uuid its prompt is found by", async () => {
    // Arrange
    const h = await bridged();
    await h.engine.onSdkMessage(remoteEcho("run the tests", REMOTE_HEX));

    // Act
    await h.engine.onSdkMessage(stampedBy(assistantMessage("00000000-0000-4000-8000-0000000000a1"), REMOTE_HEX));

    // Assert
    const adoptedId = h.persistence.buffered.find((entry) => entry.item.kind === "prompt")?.turn?.value;
    expect([adoptedId, promptVendorUuid(adoptedId ?? "")]).toEqual([REMOTE_HEX, REMOTE_HEX]);
  });

  it("is rolled back past like a prompt sent here", async () => {
    // Arrange: turn-0 and turn-1 sent here, then a prompt typed on claude.ai
    // whose turn ran and ended, all on disk.
    const h = await bridged();
    await h.engine.onSdkMessage(remoteEcho("from the phone", REMOTE_HEX));
    await h.engine.onSdkMessage(stampedBy(assistantMessage("00000000-0000-4000-8000-0000000000a2"), REMOTE_HEX));
    await h.engine.onSdkMessage(resultMessage());
    const adoptedId = h.persistence.buffered.find((entry) => entry.item.kind === "prompt")?.turn?.value ?? "";
    writeTranscript(h.configDir, h.cwd, freshSessionId((await untilQuery(h, 0)).spec), [
      { type: "user", uuid: promptVendorUuid("turn-0"), parentUuid: null, message: { role: "user", content: "first" } },
      { type: "assistant", uuid: "a0", parentUuid: promptVendorUuid("turn-0"), message: { role: "assistant", content: [] } },
      { type: "user", uuid: promptVendorUuid("turn-1"), parentUuid: "a0", message: { role: "user", content: "second" } },
      { type: "assistant", uuid: "a1", parentUuid: promptVendorUuid("turn-1"), message: { role: "assistant", content: [] } },
      { type: "user", uuid: REMOTE_HEX, parentUuid: "a1", message: { role: "user", content: "from the phone" } },
      { type: "assistant", uuid: "a2", parentUuid: REMOTE_HEX, message: { role: "assistant", content: [] } },
    ]);

    // Act
    const response = await h.engine.rollBackSession(rollBackSessionRequestFor("turn-1", ["turn-1", adoptedId]));

    // Assert
    expect(response.result.case).toBe("success");
  });

  it("is adopted all the same, and said so at warn, when Remote Control is off here", async () => {
    // Arrange
    const h = harness();
    await started(h);
    const mark = logSinkMark();
    await h.engine.onSdkMessage(remoteEcho("hello"));

    // Act
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000a1"));

    // Assert
    expect([
      prompts(h).map((prompt) => prompt.origin),
      logRecordsSince(mark).some((record) => record.level === "warn" && record.message.includes("Remote Control is off")),
    ]).toEqual([[conversationv1.PromptOrigin.REMOTE_CONTROL], true]);
  });
});

describe("a turn stopped from claude.ai", () => {
  /** A result the vendor wrote for a turn it aborted itself. */
  const interrupted = (uuid: string): SdkMessage =>
    ({
      ...resultMessage(uuid),
      subtype: "error_during_execution",
      is_error: true,
      terminal_reason: "aborted_streaming",
      errors: ["Interrupted by user"],
    }) as never;

  it("ends the shim's own turn, though the shim asked for no interrupt", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await h.engine.onSdkMessage(answering(h, assistantMessage("00000000-0000-4000-8000-0000000000a1")));

    // Act
    await h.engine.onSdkMessage(answering(h, interrupted("00000000-0000-4000-8000-0000000000f1")));

    // Assert
    const response = await startDuring(h, "turn-2");
    expect([h.fold.contexts.at(-1)?.turnId?.value, response.result.case, h.queries[0]?.query.calls.includes("interrupt")]).toEqual([
      "turn-1",
      "success",
      false,
    ]);
  });

  it("ends a turn a prompt typed on claude.ai started", async () => {
    // Arrange
    const remote = "00000000-0000-4000-8000-0000000000re";
    const h = harness();
    await started(h);
    await h.engine.setSessionRemoteControl(remoteControlRequest());
    await h.engine.onSdkMessage({
      type: "user",
      message: { role: "user", content: "start" },
      parent_tool_use_id: null,
      uuid: remote,
      session_id: "s",
      isReplay: true,
    } as never);
    await h.engine.onSdkMessage({ ...assistantMessage("00000000-0000-4000-8000-0000000000a1"), user_message_uuid: remote } as never);

    // Act
    await h.engine.onSdkMessage({ ...interrupted("00000000-0000-4000-8000-0000000000f1"), user_message_uuid: remote } as never);

    // Assert
    const response = await startDuring(h, "turn-2");
    expect(response.result.case).toBe("success");
  });
});

describe("a permission answered on claude.ai", () => {
  /** How the latest permission row settled: the decision's arm, or "open". */
  const settledAs = (h: Harness): string => {
    const rows = h.persistence.buffered.flatMap((entry) => {
      const item = entry.item;
      return item.kind === "frame" && item.frame.result.case === "update" && item.frame.result.value.update.case === "permission"
        ? [item.frame.result.value.update.value]
        : [];
    });
    const last = rows.at(-1);
    if (last === undefined) return "none";
    return last.result.case === "success" ? (last.result.value.decision.case ?? "unset") : "open";
  };

  /** Pose an ask through the query's own gate, then withdraw it, as a `control_cancel_request` does. */
  async function askAndWithdraw(h: Harness): Promise<void> {
    const controller = new AbortController();
    const canUseTool = h.queries[0]?.spec.canUseTool;
    if (canUseTool === undefined) throw new Error("no query was created");
    void canUseTool("Bash", { command: "git push" }, { signal: controller.signal, toolUseID: "toolu_push", requestId: "req_1" });
    await Promise.resolve();
    controller.abort();
  }

  it("settles the ask as answered remotely once its turn goes on, with Remote Control on", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.setSessionRemoteControl(remoteControlRequest());
    await realPrompt(h, "turn-1");
    await askAndWithdraw(h);

    // Act
    await h.engine.onSdkMessage(answering(h, assistantMessage("00000000-0000-4000-8000-0000000000a1")));

    // Assert
    expect(settledAs(h)).toBe("answeredRemotely");
  });

  it("settles the ask as the interrupt's denial when its turn ends by a user stop", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await h.engine.setSessionRemoteControl(remoteControlRequest());
    await realPrompt(h, "turn-1");
    await askAndWithdraw(h);

    // Act
    await h.engine.onSdkMessage(
      answering(h, { ...resultMessage("00000000-0000-4000-8000-0000000000f1"), terminal_reason: "aborted_tools" } as never),
    );

    // Assert
    expect(settledAs(h)).toBe("denied");
  });

  it("leaves the ask open when the vendor withdraws it with Remote Control off", async () => {
    // Arrange
    const h = harness();
    await started(h);
    await realPrompt(h, "turn-1");
    await askAndWithdraw(h);

    // Act
    await h.engine.onSdkMessage(answering(h, assistantMessage("00000000-0000-4000-8000-0000000000a1")));

    // Assert
    expect(settledAs(h)).toBe("open");
  });
});

/**
 * A SUBAGENT SPAWNED BY A SUBAGENT (2026-11-18): its spawning call is in its
 * spawner's own transcript, which only the sidecar reads, so the engine folds
 * the announcement at once and waits for the store's record of the commission
 * in the background, under its measured bound.
 */
describe("a nested spawn whose commission the engine waits for", () => {
  const LOCATOR = "a2f09";
  const AGENT = create(conversationv1.AgentIdSchema, { value: "toolu_nested" });
  const nestedStarted = {
    type: "system",
    subtype: "task_started",
    task_id: LOCATOR,
    tool_use_id: "toolu_nested",
    task_type: "local_agent",
    uuid: "00000000-0000-4000-8000-0000000000e1",
    session_id: "s",
  } as never as SdkMessage;

  async function nestedHarness(): Promise<Harness> {
    const h = harness();
    h.fold.awaitingCommissionFor = (message) => (message === nestedStarted ? LOCATOR : undefined);
    await started(h);
    return h;
  }

  it("folds the announcement before the store answers", async () => {
    // Arrange.
    const h = await nestedHarness();
    let folded = false;
    h.fold.entriesFor = (message) => {
      if (message === nestedStarted) folded = true;
      return [];
    };

    // Act.
    await h.engine.onSdkMessage(nestedStarted);

    // Assert.
    expect([folded, h.persistence.vendorTaskWaits.length, h.fold.learned]).toEqual([true, 1, []]);
  });

  it("starts the wait once, noted with the fold, under the measured bound", async () => {
    // Arrange.
    const h = await nestedHarness();

    // Act.
    await h.engine.onSdkMessage(nestedStarted);

    // Assert.
    expect(h.fold.commissionsAwaited).toEqual([LOCATOR]);
    expect(h.persistence.vendorTaskWaits.map((wait) => wait.boundMs)).toEqual([NESTED_SPAWN_RECORD_BOUND_MS]);
    expect(h.persistence.vendorTaskLookups).toEqual([]);
  });

  it("hands the fold the store's answer when it arrives and records it at INFO", async () => {
    // Arrange.
    const h = await nestedHarness();
    await h.engine.onSdkMessage(nestedStarted);
    const from = logSinkMark();
    const answer = { kind: "found", agent: AGENT, commission: create(conversationv1.AgentSubagentPromptSchema, { text: "review" }) } as const;

    // Act.
    h.persistence.vendorTaskWaits[0]?.answer(answer);
    await drainTurns();

    // Assert.
    expect(h.fold.learned).toEqual([{ taskId: LOCATOR, answer }]);
    expect(logLevelFor(from, "the store recorded the agent and commission of a subagent whose spawn this process never saw")).toBe("info");
  });

  it("records a wait the bound ended at ERROR, naming the task, the bound and the measured time", async () => {
    // Arrange.
    const h = await nestedHarness();
    await h.engine.onSdkMessage(nestedStarted);
    const from = logSinkMark();

    // Act.
    h.persistence.vendorTaskWaits[0]?.answer({ kind: "failed", detail: "AwaitAgentByVendorTask did not answer within 8000ms" });
    await drainTurns();

    // Assert.
    const message = "the store did not record a subagent's spawn within its bound; its frames restate no commission";
    expect({ level: logLevelFor(from, message), context: logContextFor(from, message) }).toMatchObject({
      level: "error",
      context: { task_id: LOCATOR, bound_ms: NESTED_SPAWN_RECORD_BOUND_MS, measured_ms: NESTED_SPAWN_RECORD_MEASURED_MS },
    });
    expect(h.fold.learned.map((learned) => learned.answer.kind)).toEqual(["failed"]);
  });
});

describe("the liveness bound", () => {
  it("gives a first start 25s, measured under the host's real load", () => {
    expect(LIVE_SIGNAL_TIMEOUT_MS).toBe(25_000);
    expect(liveSignalBound(LIVE_SIGNAL_TIMEOUT_MS, INIT_TIMEOUT_MS, 0)).toBe(25_000);
  });

  it("doubles for each start in a row the bound refused", () => {
    expect(liveSignalBound(3_000, 45_000, 2)).toBe(12_000);
  });

  it("never grows past the init bound", () => {
    expect(liveSignalBound(LIVE_SIGNAL_TIMEOUT_MS, INIT_TIMEOUT_MS, 1)).toBe(INIT_TIMEOUT_MS);
  });

  it("is the base itself when the init bound is shorter", () => {
    expect(liveSignalBound(25_000, 5, 3)).toBe(25_000);
  });
});

/**
 * A TASK NOTIFICATION WHOSE START ONLY THE PREDECESSOR SHIM SAW (2026-11-25,
 * workspace hash ca544ff6): it states no originating call, so the engine asks
 * the store for the task's call before the fold, and hands back whatever it
 * answers.
 */
describe("a task notification whose originating call this process never learned", () => {
  const TASK = "ae5578ba696980988";
  const SPAWN = create(conversationv1.AgentIdSchema, { value: "toolu_spawn" });
  const notification = {
    type: "system",
    subtype: "task_notification",
    task_id: TASK,
    status: "completed",
    uuid: "00000000-0000-4000-8000-0000000000e1",
    session_id: "s",
  } as never as SdkMessage;

  async function callHarness(): Promise<Harness> {
    const h = harness();
    h.fold.awaitingCallFor = (message) => (message === notification ? TASK : undefined);
    await started(h);
    return h;
  }

  it("hands the fold the call the store named, joined from the store", async () => {
    // Arrange.
    const h = await callHarness();
    h.persistence.vendorTasks.set(TASK, { kind: "found", agent: SPAWN, commission: undefined });
    const before = logSinkMark();

    // Act.
    await h.engine.onSdkMessage(notification);

    // Assert.
    expect(h.fold.learnedCalls).toEqual([{ taskId: TASK, answer: { kind: "found", agent: SPAWN, commission: undefined } }]);
    expect(
      logRecordsSince(before)
        .filter((record) => record.message.startsWith("the store stated the originating call"))
        .map((record) => [record.level, record.context.task_id]),
    ).toEqual([["info", TASK]]);
  });

  it("hands the fold the store's miss when it holds no record, at INFO", async () => {
    // Arrange.
    const h = await callHarness();
    const before = logSinkMark();

    // Act.
    await h.engine.onSdkMessage(notification);

    // Assert.
    expect(h.fold.learnedCalls.map((learned) => learned.answer.kind)).toEqual(["not_found"]);
    expect(
      logRecordsSince(before)
        .filter((record) => record.message.startsWith("the store holds no originating call"))
        .map((record) => [record.level, record.context.task_id]),
    ).toEqual([["info", TASK]]);
  });

  it("records an unavailable store at ERROR with the task id, and still folds the message", async () => {
    // Arrange.
    const h = await callHarness();
    h.persistence.vendorTasks.set(TASK, { kind: "failed", detail: "store_unavailable: down" });
    let folded = false;
    h.fold.entriesFor = (message) => {
      if (message === notification) folded = true;
      return [];
    };
    const before = logSinkMark();

    // Act.
    await h.engine.onSdkMessage(notification);

    // Assert.
    expect(folded).toBe(true);
    expect(
      logRecordsSince(before)
        .filter((record) => record.message.startsWith("the store could not state the originating call"))
        .map((record) => [record.level, record.context.task_id, record.context.detail]),
    ).toEqual([["error", TASK, "failed: store_unavailable: down"]]);
  });

  /** A fork resumed with INHERITED as the books its past came from, nearest first. */
  async function forkHarness(inherited: readonly string[]): Promise<Harness> {
    const h = harness({ nowMs: 1_000_100 });
    h.fold.awaitingCallFor = (message) => (message === notification ? TASK : undefined);
    writeTranscript(h.configDir, h.cwd, "fork-1", [assistantLine()]);
    const pending = h.engine.startSession(resumeRequest("fork-1", undefined, { inheritedBooks: inherited }));
    (await untilQuery(h, 0)).query.emit(initMessage({ sessionId: "fork-1" }));
    expect((await pending).result.case).toBe("success");
    return h;
  }

  it("hands the fold a fork's notification as its origin's when an inherited book holds the task", async () => {
    // Arrange.
    const h = await forkHarness(["book-parent", "book-grandparent"]);
    h.persistence.vendorTasksInLineage.set(`book-grandparent/${TASK}`, { kind: "found", agent: SPAWN, commission: undefined });
    const before = logSinkMark();

    // Act.
    await h.engine.onSdkMessage(notification);

    // Assert.
    expect(h.persistence.vendorTaskLookups).toEqual([`fork-1/${TASK}`, `book-parent/${TASK}`, `book-grandparent/${TASK}`]);
    expect(h.fold.learnedInherited).toEqual([{ taskId: TASK, book: "book-grandparent" }]);
    expect(h.fold.learnedCalls).toEqual([]);
    expect(
      logRecordsSince(before)
        .filter((record) => record.message.startsWith("the store named an origin conversation's agent"))
        .map((record) => [record.level, record.context.task_id, record.context.inherited_book, record.context.agent]),
    ).toEqual([["info", TASK, "book-grandparent", "toolu_spawn"]]);
  });

  it("asks no inherited book when the fork's own lineage holds the call", async () => {
    // Arrange.
    const h = await forkHarness(["book-parent"]);
    h.persistence.vendorTasksInLineage.set(`fork-1/${TASK}`, { kind: "found", agent: SPAWN, commission: undefined });

    // Act.
    await h.engine.onSdkMessage(notification);

    // Assert.
    expect(h.persistence.vendorTaskLookups).toEqual([`fork-1/${TASK}`]);
    expect(h.fold.learnedCalls.map((learned) => learned.answer.kind)).toEqual(["found"]);
  });

  it("hands the fold the miss when no inherited book holds the task either", async () => {
    // Arrange.
    const h = await forkHarness(["book-parent"]);

    // Act.
    await h.engine.onSdkMessage(notification);

    // Assert.
    expect(h.fold.learnedInherited).toEqual([]);
    expect(h.fold.learnedCalls.map((learned) => learned.answer.kind)).toEqual(["not_found"]);
  });

  it("records an inherited book's unavailable store at ERROR and asks no further book", async () => {
    // Arrange.
    const h = await forkHarness(["book-parent", "book-grandparent"]);
    h.persistence.vendorTasksInLineage.set(`book-parent/${TASK}`, { kind: "failed", detail: "store_unavailable: down" });
    const before = logSinkMark();

    // Act.
    await h.engine.onSdkMessage(notification);

    // Assert.
    expect(h.persistence.vendorTaskLookups).toEqual([`fork-1/${TASK}`, `book-parent/${TASK}`]);
    expect(h.fold.learnedCalls.map((learned) => learned.answer.kind)).toEqual(["failed"]);
    expect(
      logRecordsSince(before)
        .filter((record) => record.message.startsWith("the store could not state the originating call"))
        .map((record) => [record.level, record.context.task_id, record.context.detail]),
    ).toEqual([["error", TASK, "failed: store_unavailable: down"]]);
  });

  it("asks the store nothing for a message no notification awaits", async () => {
    // Arrange.
    const h = await callHarness();

    // Act.
    await h.engine.onSdkMessage(assistantMessage("00000000-0000-4000-8000-0000000000e2"));

    // Assert.
    expect(h.persistence.vendorTaskLookups).toEqual([]);
  });
});

describe("handing the session to another shim", () => {
  const SHAPE = create(shimv1.CarryShapeSchema, { value: "v1" });
  const TURN = create(conversationv1.TurnIdSchema, { value: "turn-1" });

  function detachRequest(successor = SHAPE): shimv1.DetachSessionRequest {
    return create(shimv1.DetachSessionRequestSchema, { successor });
  }

  function attachRequest(carryPath: string): shimv1.StartSessionRequest {
    return create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: agentProfile(),
      source: {
        case: "attach",
        value: create(shimv1.StartSessionAttachSchema, { detached: create(shimv1.DetachedSessionSchema, { carryPath }) }),
      },
    });
  }

  /** A session whose child is held and whose vendor takes every prompt, in the shim about to be replaced. */
  async function holding(options: Parameters<typeof harness>[0] = {}): Promise<Harness> {
    const h = harness({ holdVendorChild: true, drainPrompts: [], ...options });
    await started(h);
    return h;
  }

  /** The held child of H's one query. */
  function childOf(h: Harness): ScriptedHeldChild {
    const child = h.children[0];
    if (child === undefined) throw new Error("the session's query was given no held child");
    return child;
  }

  /** Detach H and answer where its state was left. */
  async function letGoOf(h: Harness): Promise<string> {
    const response = await h.engine.detachSession(detachRequest());
    if (response.result.case !== "success") throw new Error(`the detach was refused: ${response.result.value?.detail ?? ""}`);
    return response.result.value.detached?.carryPath ?? "";
  }

  /** Why a detach was refused, and with what words. */
  async function refusal(h: Harness, successor = SHAPE): Promise<{ cause: string | undefined; detail: string }> {
    const response = await h.engine.detachSession(detachRequest(successor));
    if (response.result.case !== "failure") throw new Error("the detach was not refused");
    return { cause: response.result.value.cause.case, detail: response.result.value.detail };
  }

  /** The shim that replaces FIRST, over the same directories. */
  function successorOf(first: Harness, options: Parameters<typeof harness>[0] = {}): Harness {
    return harness({ holdVendorChild: true, drainPrompts: [], over: { stateDir: first.stateDir, configDir: first.configDir }, ...options });
  }

  function startedSession(response: shimv1.StartSessionResponse): conversationv1.SessionStarted {
    if (response.result.case !== "success" || response.result.value.session === undefined) {
      throw new Error(`the attach was refused: ${response.result.case === "failure" ? response.result.value.detail : "no session"}`);
    }
    return response.result.value.session;
  }

  describe("the shim that lets go", () => {
    it("ends without an error, as one whose session went on elsewhere", async () => {
      const h = await holding();
      await letGoOf(h);
      expect([h.exits, h.left]).toEqual([[0], ["handed_over"]]);
    });

    it("gives both claims back", async () => {
      const h = await holding();
      await letGoOf(h);
      expect(h.released).toEqual([...h.locks, `workspace:${h.cwd}`]);
    });

    it("concludes nothing of the turn in flight, which goes on", async () => {
      const h = await holding();
      await realPrompt(h, "turn-1");
      await drainTurns();
      const rows = [h.persistence.buffered.length, h.persistence.durable.length];
      await letGoOf(h);
      expect([h.persistence.buffered.length, h.persistence.durable.length]).toEqual(rows);
    });

    it("leaves an open ask unanswered, which the next shim answers", async () => {
      const h = await holding();
      const { spec } = await untilQuery(h, 0);
      const ask = spec.canUseTool("Bash", {}, { signal: new AbortController().signal, toolUseID: "toolu_1", requestId: "r" });
      await Promise.resolve();
      childOf(h).waiting = { ours: [], asks: ["r"], theirs: [] };
      await letGoOf(h);
      expect(await settledSoon(ask)).toBe(false);
    });

    it("ends every WatchSession stream, so its reader opens one on the next shim", async () => {
      const h = await holding();
      const watch = h.engine.watchSession(create(shimv1.WatchSessionRequestSchema, {}))[Symbol.asyncIterator]();
      await watch.next();
      await letGoOf(h);
      let step = await watch.next();
      while (step.done !== true) step = await watch.next();
      expect(step.done).toBe(true);
    });

    it("serves no verb afterward", async () => {
      const h = await holding();
      await letGoOf(h);
      await expect(realPrompt(h, "turn-2")).rejects.toThrow("handed to another shim");
    });

    it("has nothing to stand down afterward", async () => {
      const h = await holding();
      await letGoOf(h);
      expect(await h.engine.standDown("SIGTERM")).toBe(0);
      expect(h.children.map((child) => child.asked)).toEqual([["hold", "cut"]]);
    });

    it("keeps a prompt that arrives while it lets go, and serves it when the detach fails", async () => {
      const h = await holding();
      const flushed = settleable<{ lostRows: number }>();
      const flushing = settleable<void>();
      h.persistence.flush = () => {
        flushing.resolve();
        return flushed.promise;
      };
      const refused = refusal(h);
      await flushing.promise;
      const prompt = startDuring(h, "turn-1");
      expect(await settledSoon(prompt)).toBe(false);
      flushed.resolve({ lostRows: 1 });
      expect((await refused).cause).toBe("handoffFailed");
      expect((await prompt).result.case).toBe("success");
    });

    it("forgets a child that ended by itself", async () => {
      const h = await holding();
      const file = heldChildFile(h.stateDir, workspaceLockKey(h.cwd));
      expect(existsSync(file)).toBe(true);
      h.queries[0]?.spec.onChildExit?.({ code: 0, signal: null });
      expect(existsSync(file)).toBe(false);
    });
  });

  describe("a detach that is refused", () => {
    it.each([
      {
        name: "a call is being answered",
        arrange: async (h: Harness) => {
          const { query } = await untilQuery(h, 0);
          query.setModel = () => new Promise(() => undefined);
          void h.engine.setSessionModel(
            create(shimv1.SetSessionModelRequestSchema, { model: create(conversationv1.AgentModelSchema, { name: "claude-opus-5" }) }),
          );
          await drainTurns();
        },
        says: "setSessionModel",
      },
      {
        name: "a stopped turn waits for its result",
        arrange: async (h: Harness) => {
          await realPrompt(h, "turn-1");
          await h.engine.killTurn(create(shimv1.KillTurnRequestSchema, { turn: TURN }));
        },
        says: "a stopped turn waits for its result",
      },
      {
        name: "a keep-alive runs",
        arrange: async (h: Harness) => {
          keepaliveNow(h);
          await drainTurns();
        },
        says: "keep",
      },
      {
        name: "a hook of the shim's runs",
        arrange: (h: Harness) => {
          childOf(h).waiting = { ours: [], asks: [], theirs: ["hook"] };
          return Promise.resolve();
        },
        says: "run in this process",
      },
      {
        name: "the vendor waits on an ask the gate has not heard",
        arrange: (h: Harness) => {
          childOf(h).waiting = { ours: [], asks: ["r"], theirs: [] };
          return Promise.resolve();
        },
        says: "the gate holds 0",
      },
    ])("is busy while $name", async ({ arrange, says }) => {
      const h = await holding();
      await arrange(h);
      const { cause, detail } = await refusal(h);
      expect(cause).toBe("busy");
      expect(detail).toContain(says);
      expect(h.exits).toEqual([]);
    });

    it("is busy while the vendor has not taken a prompt sent to it", async () => {
      const h = harness({ holdVendorChild: true });
      await started(h);
      await realPrompt(h, "turn-1");
      expect(await refusal(h)).toEqual({ cause: "busy", detail: "the vendor has not taken a prompt sent to it" });
    });

    it("is refused for good when no session was started", async () => {
      expect((await refusal(harness({ holdVendorChild: true }))).cause).toBe("noSession");
    });

    it("is refused when the successor reads another shape", async () => {
      const h = await holding();
      expect((await refusal(h, create(shimv1.CarryShapeSchema, { value: "v2" }))).cause).toBe("shapeDiffers");
      expect(childOf(h).asked).toEqual([]);
    });

    it("is refused when the vendor child is not held", async () => {
      const h = harness({ drainPrompts: [] });
      await started(h);
      expect((await refusal(h)).cause).toBe("handoffFailed");
    });
  });

  describe("the shape a build reads", () => {
    it("is answered", async () => {
      const { result } = await harness().engine.describeCarry(create(shimv1.DescribeCarryRequestSchema, {}));
      expect(result.case === "success" ? result.value.shape?.value : undefined).toBe("v1");
    });

    it("is refused by a build that was given none", async () => {
      const { result } = await harness({ carryShape: null }).engine.describeCarry(create(shimv1.DescribeCarryRequestSchema, {}));
      expect(result.case).toBe("failure");
    });
  });

  describe("the shim that takes over", () => {
    it("joins the same child and opens no conversation of its own", async () => {
      const first = await holding();
      const next = successorOf(first);
      startedSession(await next.engine.startSession(attachRequest(await letGoOf(first))));
      const held = next.queries[0]?.spec.heldChild?.source;
      expect(held?.kind === "attach" ? [held.cut.child.socket, Buffer.from(held.cut.undelivered).toString()] : undefined).toEqual([
        childOf(first).ref.socket,
        "left",
      ]);
      expect(next.persistence.producer).toBe(first.persistence.producer);
    });

    it("answers the turn in flight, and closes it when its result comes", async () => {
      const first = await holding();
      await realPrompt(first, "turn-1");
      await drainTurns();
      const next = successorOf(first);
      const session = startedSession(await next.engine.startSession(attachRequest(await letGoOf(first))));
      expect(session.turnInFlight?.value).toBe("turn-1");

      next.queries[0]?.query.emit(answering(first, resultMessage()));
      await drainTurns();
      expect((await startDuring(next, "turn-2")).result.case).toBe("success");
    });

    it("names the build it is, and the child's own version", async () => {
      const first = await holding();
      const next = successorOf(first);
      const session = startedSession(await next.engine.startSession(attachRequest(await letGoOf(first))));
      expect([session.runtime?.shimBuildSha, session.runtime?.agentBinaryVersion]).toEqual(["sha", "2.1.999"]);
    });

    it.each([
      { name: "stands the ask the vendor put to it again", again: true, want: ["toolu_1"] },
      { name: "withdraws an ask the vendor no longer waits on", again: false, want: [] },
    ])("$name", async ({ again, want }) => {
      const first = await holding();
      const ask = { toolUseID: "toolu_1", requestId: "r" };
      void (await untilQuery(first, 0)).spec.canUseTool("Bash", {}, { signal: new AbortController().signal, ...ask });
      await Promise.resolve();
      childOf(first).waiting = { ours: [], asks: ["r"], theirs: [] };
      const next = successorOf(first, {
        onQueryCreated: (_query, spec) => {
          if (again) void spec.canUseTool("Bash", {}, { signal: new AbortController().signal, ...ask });
        },
      });
      const session = startedSession(await next.engine.startSession(attachRequest(await letGoOf(first))));
      expect(session.openAsks.map((open) => open.ask.value?.id?.value)).toEqual(want);
    });

    it("leaves Remote Control to the child, which still has it on", async () => {
      const first = await holding();
      await first.engine.setSessionRemoteControl(create(shimv1.SetSessionRemoteControlRequestSchema, { enabled: true, name: "parser-fix" }));
      const next = successorOf(first);
      await next.engine.startSession(attachRequest(await letGoOf(first)));
      await drainTurns();
      expect(next.queries[0]?.query.remoteControlCalls).toEqual([]);
    });

    it("can itself be let go", async () => {
      const first = await holding();
      const next = successorOf(first);
      await next.engine.startSession(attachRequest(await letGoOf(first)));
      const third = successorOf(first);
      startedSession(await third.engine.startSession(attachRequest(await letGoOf(next))));
    });

    it("uses a carry once", async () => {
      const first = await holding();
      const carryPath = await letGoOf(first);
      await successorOf(first).engine.startSession(attachRequest(carryPath));
      expect(existsSync(carryPath)).toBe(false);
    });

    it("hands the message loop no barrier line of an earlier shim's", async () => {
      const first = await holding();
      const next = successorOf(first);
      await next.engine.startSession(attachRequest(await letGoOf(first)));
      next.queries[0]?.query.emit({ type: BARRIER_TYPE, token: "stale" } as never);
      await drainTurns();
      expect(next.fold.seen).toEqual([]);
    });
  });

  describe("an attach that fails", () => {
    it.each([
      { name: "the carry is missing", options: {}, carryPath: "/nowhere/x.carry" },
      { name: "the carry is of another shape", options: { carryShape: "v2" }, carryPath: undefined },
      { name: "the query cannot be opened", options: { createQueryRejection: new Error("no query") }, carryPath: undefined },
      {
        name: "the vendor never answers",
        options: { holdLiveSignal: true, liveSignalTimeoutMs: 1 },
        carryPath: undefined,
      },
    ])("ends the shim when $name", async ({ options, carryPath }) => {
      const mark = logSinkMark();
      const first = await holding();
      const left = await letGoOf(first);
      const next = successorOf(first, options);
      const response = await next.engine.startSession(attachRequest(carryPath ?? left));
      expect(failureCause(response)).toBe("attachFailed");
      expect(next.left).toEqual(["attach_failed"]);
      expect(next.released).toHaveLength(next.locks.length + next.workspaceLocks.length);
      expect(logRecordsSince(mark).map((record) => record.message)).toContain(
        "the running session could not be taken over; its vendor child is ended, and this shim with it",
      );
    });

    it("closes the query it opened", async () => {
      const first = await holding();
      const next = successorOf(first, { holdLiveSignal: true, liveSignalTimeoutMs: 1 });
      await next.engine.startSession(attachRequest(await letGoOf(first)));
      expect(next.queries[0]?.query.calls).toContain("close");
    });

    it("answers conversation_owned, and stays up, when another shim holds the claim", async () => {
      const first = await holding();
      const next = successorOf(first, { lockThrows: true });
      const response = await next.engine.startSession(attachRequest(await letGoOf(first)));
      expect(failureCause(response)).toBe("conversationOwned");
      expect([next.exits, next.queries]).toEqual([[], []]);
    });
  });

  it("drops a carry nobody took once an ordinary start holds the workspace", async () => {
    const first = await holding();
    const carryPath = await letGoOf(first);
    await started(successorOf(first));
    expect(existsSync(carryPath)).toBe(false);
  });
});
