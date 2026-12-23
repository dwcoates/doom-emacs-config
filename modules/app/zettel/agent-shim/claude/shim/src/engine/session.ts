/**
 * engine/session.ts — THE session engine.
 *
 * RESPONSIBILITY. The one implementation of {@link Engine}: it owns the single
 * vendor query, drives `StartSession` fresh and resume, applies
 * `SetSessionModel` at a turn boundary and `SetSessionPermissionMode`
 * immediately, performs `Hibernate` and `KillSession`, fans WatchSession out,
 * and carries the SIGTERM stand-down.
 *
 * THE SESSION LOCK IS TAKEN HERE, NOT IN main.ts. `main.ts` takes the WORKSPACE
 * lock at startup because a workspace is knowable from argv; the session lock
 * is keyed by the VENDOR SESSION ID, which does not exist until StartSession
 * pre-mints it (fresh) or is handed it (resume). It is taken BEFORE the SDK is
 * touched — a shim that started a query and then discovered another shim owned
 * the conversation would already have two writers on one transcript — and held
 * for the process lifetime.
 *
 * STATELESSNESS. The engine accumulates NOTHING of variable size. History is
 * served from the store, never from memory; the joins it keeps are constant
 * (the pending permission callbacks, the live task table, spawn provenance).
 *
 * TEARDOWN ORDER, WHICH IS NOT NEGOTIABLE: resolve every pending permission
 * callback as denied (an unresolved one wedges the vendor process), then stop
 * the live work, then end the query, then wait for every store write to be
 * acked, then exit. Ending the query first would abandon writes the record
 * needs.
 */
import { randomUUID } from "node:crypto";
import { existsSync } from "node:fs";
import { create } from "@bufbuild/protobuf";
import { bindLog, clearRequestId, onLogSinkPoisoned, renderMessage, setClaudeSessionId, setRequestId, type LogMessage } from "../log.js";
import { conversationv1, shimv1 } from "../proto.js";
import {
  acquireSessionLock,
  acquireWorkspaceLock,
  describeLockHolderHow,
  LockHeldError,
  LockHolderUnavailableError,
  workspaceLockPath,
} from "../locks.js";
import type { LockRelease } from "../locks.js";
import { workspaceLockKey } from "../locks.js";
import { adoptAgentBinary, carryAgentBinary, recordAgentBinaryVersion, requireSessionRuntime } from "../build-identity.js";
import { barrierToken, endLeftoverChild, heldChildRecord, type HeldChildControl, type HeldChildCut, type HeldChildRequest, type HolderPlace } from "../sdk/held-child.js";
import { CarryUnreadableError, copyCarry, dropCarries, heldChildFile, takeCarry, writeCarry, type CarryFile, type SessionCarry } from "./carry.js";
import { controlBlocker, SessionDetach } from "./detach.js";
import { isAgentTaskType, taskKindOf } from "../convert/detached.js";
import { appliedEffortOf, effortLevelOf, vendorEffortLevel } from "../convert/effort.js";
import { boundaryChange } from "./boundary-change.js";
import { PromptQueue } from "./prompt-queue.js";
import { denyResult } from "./deny-result.js";
import { repairEmptyErrorResults } from "./transcript-repair.js";
import { beatParkedConversation } from "./parked-keepalive.js";
import { askSideQuery } from "./side-query.js";
import { chainPermissionMode, chunkConversation, renderConversation, summarizerPrompt } from "./conversation-text.js";
import type { NormalizedApiUsage } from "../api-usage.js";
import { reviseResponse, type RevisionCut } from "./revise-response.js";
import type { VendorBinding } from "../sdk/real-query.js";
import { mainAgentId, promptVendorUuid, subagentId, toolCallActivityId } from "../convert/ids.js";
import { hookBlockingText } from "../convert/hooks.js";
import { redactVendorMessage } from "../convert/terminals.js";
import {
  BoundExceededError,
  openingErrorVerdict,
  startFailureLabel,
  VendorStartError,
  type VendorStartBound,
} from "./start-failure.js";
import { contextCutUpsertKey, terminalUpsertKey } from "../store/keys.js";
import { updateEntry } from "../store/update-entry.js";
import { PersistenceError, REPAINT } from "../store/persistence.js";
import { describeDetachedWorkAnswer } from "../store/detached-work.js";
import {
  describeVendorTaskAnswer,
  NESTED_SPAWN_RECORD_BOUND_MS,
  NESTED_SPAWN_RECORD_MEASURED_MS,
} from "../store/locator.js";
import type { AgentPageSession, PersistEntry, Persistence, RecordPlace } from "../store/persistence.js";
import {
  announceLiveWork,
  bashUnitsWithoutCommand,
  groupRunsByOwner,
  ownedRunsOf,
  type OwnedRun,
  closingAbandonedAsk,
  closingAgentTerminal,
  openAskId,
  closingMonitorTerminal,
  findMonitorCall,
  closingSubagentTerminal,
  findAnnouncedKind,
  findUnit,
  holdsUnitRow,
  resumedAgentAnnouncement,
  revivalFate,
  resumedRecipient,
  stoppedBashTerminal,
} from "../store/reconcile.js";
import type {
  CanUseToolLike,
  PermissionModeLike,
  QueryLike,
  SdkMessage,
  SdkUserMessage,
  SdkUserMessageReplay,
  ContextUsageLike,
  McpServerStatusLike,
  ModelInfoLike,
  SlashCommandLike,
} from "../sdk/types.js";
import { RemoteControl } from "./remote-control.js";
import { classifyReplay, isReplay, OwnSends } from "./replays.js";
import {
  forkPointAnswered,
  forkSessionAnswered,
  forkSessionRefused,
  hibernateAcked,
  hibernateRefused,
  sendKeepaliveNoSession,
  sendKeepaliveSent,
  sendKeepaliveSkipped,
  sendKeepaliveSubmitFailed,
  type SendKeepaliveSkipReason,
  carryDescribed,
  detachSessionDetached,
  detachSessionRefused,
  killSessionClosed,
  killSessionRefused,
  rollBackSessionRefused,
  rollBackSessionSucceeded,
  sessionFault,
  setSessionAutoCompactionRefused,
  setSessionAutoCompactionSucceeded,
  setSessionEffortRefused,
  setSessionModelRefused,
  setSessionPermissionModeRefused,
  setSessionRemoteControlRefused,
  setSessionRemoteControlSucceeded,
  startSessionRefused,
  startSessionStarted,
  summarizeConversationCarried,
  summarizeConversationCompacted,
  summarizeConversationRefused,
  transcriptsRead,
  transcriptsRefused,
  type VendorStartCause,
  type VendorStartRetry,
} from "../service/failures.js";
import type { Engine } from "./engine.js";
import { readTranscripts } from "./transcripts.js";
import {
  createTranscriptIndex,
  planCut,
  readLiveChain,
  readLiveConversation,
  vendorCutRefusal,
  type CutPlan,
  type GuardArming,
  type TranscriptIndex,
} from "./rollback.js";
import { settleable, type Settleable } from "./settleable.js";
import {
  MERGE_QUEUE_SKILL,
  autoCompactionFromProto,
  autoCompactionToProto,
  profileFromProto,
  startingAutoCompaction,
  type AutoCompaction,
  type SessionProfile,
} from "./profile.js";
import type { EngineFold, FoldContext, LastChange } from "./fold-context.js";
import { normalizeModel, SYNTHETIC_MODEL } from "../model.js";
import { TRUST_KEY, VENDOR_CONFIG_FILE, trustRoot } from "../trust.js";
import { recordTimestampMs } from "../convert/place.js";
import { compactionIdField, compactionTracker, fastModeUpdate } from "../convert/session-updates.js";
import { SerialProbe } from "./serial-probe.js";
import { InFlight, type InFlightOutcome } from "./in-flight.js";
import { planUsageUpdate } from "../convert/plan-usage.js";
import { backupPath, backupTranscript } from "./backup.js";
import {
  appendCompactionLines,
  compactionLines,
  contextCutCompacted,
  contextCutFailed,
  readAmbient,
  summarizerFailure,
  summarizerSpentTokens,
  type CompactionFigures,
  type SummarizerFailure,
} from "./compaction.js";
import {
  cacheRequestOf,
  judgeCold,
  readTranscriptFacts,
  sessionCacheLapse,
  sessionCold,
  underColdGateFloor,
  type TranscriptFacts,
  type TranscriptLine,
} from "./cold.js";
import { TranscriptTitleTail } from "./title.js";
import { sessionTitleUpdate } from "../convert/session-title.js";
import { catalogOption } from "../convert/model-catalog.js";
import { commandCatalogOf, commandCatalogUpdate, sameSkillFiles, skillFilesOf, type SkillFiles } from "../convert/command-catalog.js";
import { ForegroundUnitTable, activitySettled } from "./foreground.js";
import { OpenActivity } from "./open-activity.js";
import { LiveWorkTable, ShellRunStarts, type LiveWorkEntry } from "./detached.js";
import {
  createAgentIdentityStore,
  mintVendorSessionId,
  SessionIdentity,
  type AgentIdentityStore,
} from "./identity.js";
import { ForkPointTracker, type ForkPointAnswer, type OpenForkTurn } from "./fork-point.js";
import {
  forkableRecords,
  forkSession as forkVendorConversation,
  openerIsFirstDetail,
  openerPlace,
  recordOfToken,
  resolveUpTo,
  type ForkVendorSession,
} from "./fork-session.js";
import {
  conversationRecordUuid,
  detachedWorkContext,
  KEEPALIVE_INTERVAL_MS,
  KeepaliveCadence,
  KeepaliveRewind,
  keepaliveFailed,
  KeepaliveScope,
  keepalivePromptText,
  REAL_SCHEDULER,
  transcriptCacheAnchor,
  type AskedBeatRefusal,
  type CacheAnchor,
  type KeepaliveAttribution,
  type KeepaliveScheduler,
  type RecordTurn,
  type RewindObligation,
} from "./keepalive.js";
import { UpdateGaps } from "./update-gaps.js";
import { ResponseWait } from "./response-wait.js";
import { SendLedger, type AbsorbedTurn, type Send, type SendVerdict, type VendorTurn } from "./sends.js";
import { PEER_ADMISSION_BUDGET_MS, PeerAdmissions, commandLifecycleOf, peerContent, peerDeclarationOf, type PeerDeclaration } from "./peer-send.js";
import {
  DEFAULT_PERMISSION_MODE,
  fromVendorPermissionMode,
  PermissionGate,
  toVendorPermissionMode,
} from "./permission-gate.js";
import { Measurements, MeasurementsCursor, processHeap, sampleEventLoop, withMeasurements, type Wait } from "./measurements.js";
import { SEND_MESSAGE_TOOL } from "../sdk/zettel-hooks.js";
import { causeOfOrigin, MAIN_AGENT, UNSTATED_SUBAGENT_TYPE } from "./vendor-spend.js";
import { spawnsSubagent } from "../convert/tools/registry.js";
import { SessionPushes } from "./pushes.js";
import { probeVendorFact } from "./vendor-probe.js";
import { awaitMcpSettled } from "./mcp-settle.js";
import { VendorCadence } from "./vendor-cadence.js";
import { type LoopPark, loopParkFields } from "./loop-park.js";
import {
  classifyAgentFailure,
  NetworkResume,
  networkChangedResponse,
  type ProbeAnswer,
  type ReachabilityProbe,
  type ResumeDelivery,
} from "./network-resume.js";
import { NETWORK_RESUME_SOURCE, VENDOR_ERROR_RETRY_SOURCE, type ShimPromptDelivery, type ShimPromptSource } from "./shim-prompt.js";
import {
  VendorErrorRetry,
  retryVendorErrorNowResponse,
  stampRetryPromise,
  vendorErrorRetryUpdate,
  type RateLimitReading,
} from "./vendor-error-retry.js";
import { REAL_SKILL_WATCH_FS, SkillSetWatch, skillDirsOf, type SkillWatchFs } from "./skill-watch.js";
import { networkReach, type NetworkReach } from "./network-reach.js";
import {
  KEEPALIVE_YIELD_BUDGET_MS,
  TurnEngine,
  promptEntry,
  buildPrompt,
  textSaid,
  type OpenTurn,
  type SessionContext,
} from "./turn.js";
import { saidContent, saidContentShape, type SaidContent } from "./said-content.js";
import { transcriptPath } from "./vendor-paths.js";
import { spawningCallOfMessage } from "../convert/fold-context.js";

const LOGGER = bindLog("shim.engine.session", { component: "shim-engine-session", operation: "shim.engine.session" });

/** How the engine asks for a query; the factory behind it is real or fake. */
export interface QuerySpec {
  /** The kind of session: what the vendor is given (settings, tools, prompt). */
  readonly profile: SessionProfile;
  /**
   * Whether the vendor compacts a full context on its own: the session's
   * setting in force when the query opens. Filled by the engine's one query
   * opener (`openQuery`), never by a call site, so every vendor process the
   * session opens starts under the same setting.
   */
  readonly autoCompaction: AutoCompaction;
  readonly binding: VendorBinding;
  /**
   * The workspace's name, as StartSession stated it
   * (`shim.v1.StartSessionRequest.workspace_name`). Every query of the session
   * carries it, so every one is handed the same system prompt.
   */
  readonly workspaceName: string;
  readonly model?: string;
  readonly permissionMode: PermissionModeLike;
  readonly canUseTool: CanUseToolLike;
  /**
   * Refuse EVERY tool call with this reason, whatever the permission mode:
   * `canUseTool` is asked only for the calls the mode does not allow by
   * itself. Set for a query that must run in a conversation's own mode and
   * do no work there.
   */
  readonly refuseTools?: string;
  readonly abortController: AbortController;
  /** The rewind: resume only THROUGH this record. */
  readonly resumeSessionAt?: string;
  /**
   * With `resumeSessionAt`: the prompt uuid of the ONE turn a rollback drops,
   * which arms the vendor's guard against dropping anything else (sdk.d.ts,
   * `resumeDropsTurn`). Set by RollBackSession only for a single dropped turn
   * whose entries past the fork point the guard would all let go
   * (engine/rollback.ts, `GuardArming`); never on a resume.
   */
  readonly resumeDropsTurn?: string;
  readonly prompt: AsyncIterable<SdkUserMessage>;
  /**
   * Every chunk the vendor child writes to stderr.
   *
   * THE VENDOR'S OWN WORDS FOR ITS OWN FAILURE. A CLI that refuses a resume
   * says so on stderr and then simply never announces the session, so without
   * this the shim can only report the silence it observed, never the reason the
   * child printed. Optional: the mocked vendor has no child and no stderr.
   */
  readonly onStderr?: (chunk: string) => void;
  /**
   * How the vendor child ENDED: its exit code, or the signal that killed it.
   *
   * THE FACT A DEATH WAS OTHERWISE MISSING. When the query goes the shim has
   * the SDK's wording for the STREAM ending and nothing about the process, so
   * a vendor that died mid-morning on 2026-09-14 left three messages about
   * transports and nothing at all about why its process was gone. Optional:
   * the mocked vendor has no child to end.
   */
  readonly onChildExit?: (exit: VendorEnd) => void;
  /**
   * Have the child held outside this shim, so the session can be handed to the
   * shim that replaces it (sdk/held-child.ts). Set for the session's own query
   * and for no side query.
   */
  readonly heldChild?: HeldChildRequest;
  /**
   * The vendor child was SPAWNED: from here on its end is owed through
   * `onChildExit`, and a query that replaces this one waits for it
   * (`replaceQuery`). Optional: the mocked vendor has no child, so nothing
   * waits on one.
   */
  readonly onChildSpawn?: () => void;
  /**
   * Have the vendor echo every user message it takes into a turn
   * (`--replay-user-messages`, sdk/real-query.ts). Set on every agent
   * session's own query, so Remote Control can be turned on without a new
   * vendor process; a side query never asks for it.
   */
  readonly replayUserMessages?: boolean;
}

/**
 * How the vendor child ended: its exit code, the signal that killed it, or —
 * for a child that never ran — the errno its spawn failed with.
 */
export interface VendorEnd {
  readonly code: number | null;
  readonly signal: string | null;
  readonly spawnErrno?: string;
}

/**
 * The spawn errnos that say the binary cannot run at all (missing, or not
 * executable): a start that met one is REJECTED, never retried.
 */
const UNSPAWNABLE_ERRNOS: ReadonlySet<string> = new Set(["ENOENT", "EACCES"]);

/** A session query's vendor child, as its spawner reported it. */
interface VendorChild {
  spawned: boolean;
  /** What lets the child go, when it is held outside this shim. */
  held?: HeldChildControl;
  readonly ended: Settleable<VendorEnd>;
}

/** Build one query. `--fake` swaps the implementation and nothing else. */
export type CreateQuery = (spec: QuerySpec) => Promise<QueryLike>;

/**
 * Everything one HEADLESS INFERENCE call needs (sdk/real-query.ts,
 * `realInferenceOptions`): a model and a prompt, and NOTHING that names a
 * session. The spec has no binding, no profile and no workspace name, so a
 * call built from it cannot resume, fork or write any conversation: the cold
 * gate's summarizer can never reach the workspace's transcript.
 */
export interface InferenceSpec {
  /** The model to answer with, or absence for the account default. */
  readonly model?: string;
  readonly abortController: AbortController;
  readonly prompt: AsyncIterable<SdkUserMessage>;
}

/** Build one headless inference call. `--fake` swaps the implementation and nothing else. */
export type CreateInference = (spec: InferenceSpec) => Promise<QueryLike>;

/** Everything the engine needs that it does not own. */
interface EngineDeps {
  readonly persistence: Persistence;
  readonly fold: EngineFold;
  readonly createQuery: CreateQuery;
  /** The headless inference call the cold gate's summarizer runs on; `--fake` swaps it with the query. */
  readonly createInference: CreateInference;
  /** The vendor's session fork, real or mocked; `--fake` swaps it with the query. */
  readonly forkVendorSession: ForkVendorSession;
  readonly runtime: { shimBuildSha: string; sdkVersion: string };
  readonly env: {
    readonly stateDir: string;
    readonly configDir: string;
    readonly cwd: string;
  };
  readonly nowMs: () => number;
  /**
   * The wait between a watch's measurements frames (engine/measurements.ts).
   * Unset is the process's own timer; a test supplies one it releases by hand.
   */
  readonly measurementsWait?: Wait;
  /**
   * The filesystem the watch on the vendor's skills reads (engine/skill-watch.ts).
   * Unset is the platform's own; a test supplies one it fires by hand.
   */
  readonly skillWatchFs?: SkillWatchFs;
  /**
   * The event-loop sampler's clock and lifetime (engine/measurements.ts,
   * sampleEventLoop): main.ts always supplies the process's own, for the
   * process's whole life. Unset samples nothing, which is what a suite that
   * drives no clock wants.
   */
  readonly eventLoopSampling?: {
    readonly wait: Wait;
    readonly monoMs: () => number;
    readonly signal: AbortSignal;
  };
  /**
   * Mints the client uuid a keep-alive send carries, the one the vendor echoes
   * on every reply to it (engine/keepalive.ts, `KeepaliveScope`). Injected so a
   * suite can stamp its scripted replies; production mints a random one.
   */
  readonly newUuid?: () => string;
  /**
   * Mints the vendor session id a FRESH conversation starts under, and the one
   * a cold gate's clear binds. Injected so a drive that must write the same
   * rows twice can name it; production mints a random one
   * (engine/identity.ts, `mintVendorSessionId`).
   */
  readonly mintVendorSessionId?: () => string;
  /**
   * Derives the vendor uuid a turn's prompt is sent under from its turn id —
   * `promptVendorUuid` (convert/ids.ts), and nothing else in production.
   * Injected only so a suite can observe each derived uuid it must stamp
   * scripted replies with.
   */
  readonly promptUuid?: (turnId: string) => string;
  /** Injected so a suite never waits on a clock. */
  readonly scheduler?: KeepaliveScheduler;
  /** Injected so a suite never waits on a clock while the start waits for pending MCP servers. */
  readonly mcpSettleSleep?: (ms: number) => Promise<void>;
  /**
   * Set under `--fake`: the offline vendor's `slow` server is a fixture that
   * stays `pending` forever to exercise the status listing, not a connector
   * mid-connect, so waiting on it would only burn the bound.
   */
  readonly skipMcpSettle?: boolean;
  /** Injected so a suite can fire the pending-server bound; production uses `MCP_SETTLE_BOUND_MS`. */
  readonly mcpSettleBoundMs?: number;
  /** Injected so a suite substitutes a temp directory without a state dir. */
  readonly identityStore?: AgentIdentityStore;
  /** Injected so a suite can take no kernel lock. */
  readonly acquireLock?: (sessionId: string) => LockRelease | Promise<LockRelease>;
  /**
   * How the engine hears that the shim's durable log sink was poisoned;
   * `log.ts`'s own subscription when unset. Injected so a suite can poison a
   * sink of its own without touching the process-wide one, which a poisoning
   * would end for every later test.
   */
  readonly onLogSinkPoisoned?: (listener: (cause: Error) => void) => () => void;
  /**
   * Injected so a suite can take no kernel workspace lock.
   *
   * THE WORKSPACE LOCK IS A SESSION CLAIM, NOT A PROCESS ONE (rollout ruling,
   * 2026-09-02). A shim that has been spawned but has no session is INERT: it
   * serves shim.v1 and holds NEITHER lock, so a prelaunched inert shim can sit
   * beside the live one it is about to replace instead of blocking forever on
   * a lock the live shim holds for its lifetime. The claim is still made
   * before the SDK is ever touched, and still held for the process lifetime
   * once a session exists, so the daemon's probe semantics are unchanged: a
   * HELD workspace lock still means a live shim owns the conversation.
   */
  readonly acquireWorkspaceLock?: (cwd: string) => LockRelease | Promise<LockRelease>;
  /** The LAST-RESORT bound on a child that answers nothing at all. */
  readonly initTimeoutMs?: number;
  /** How long StartSession waits for its one control round-trip to answer. */
  readonly liveSignalTimeoutMs?: number;
  /** How long a replaced query's vendor child may take to exit ({@link VENDOR_EXIT_BOUND_MS}). */
  readonly vendorExitBoundMs?: number;
  /**
   * How much LATER than now the cold gate judges a transcript, when something
   * overrode the default of zero.
   *
   * `main.ts` fills this ONLY for a `--fake` process. It is how a suite
   * resumes a conversation "two hours later" without waiting two hours: the
   * seed turn is stamped honestly by every producer, and only the gate's
   * reading of the time passed moves. Back-dating the seed's transcript
   * instead made two producers state places hours apart for one entry.
   */
  readonly coldGateLaterMs?: number;
  /**
   * How long a `StartTurn` waits behind the shim's own keep-alive, when
   * something overrode {@link KEEPALIVE_YIELD_BUDGET_MS}. A suite shortens it
   * to reach the bound's refusal; production always uses the constant.
   */
  readonly keepaliveYieldBudgetMs?: number;
  /**
   * How long an agent's prompt waits for the vendor to say it queued or held
   * it, when something overrode {@link PEER_ADMISSION_BUDGET_MS}. A suite
   * shortens it to reach the bound's refusal; production uses the constant.
   */
  readonly peerAdmissionBudgetMs?: number;
  /**
   * The teardown's per-tail conclusion budget, when something overrode the
   * module constant.
   *
   * `main.ts` fills this ONLY for a `--fake` process; a real session always
   * bounds on {@link WATCHER_CONCLUSION_BUDGET_MS}, whose own doc states what
   * its size is answerable to. It is a LAST RESORT bound either way — the
   * ordering it protects is unchanged by its size.
   */
  readonly watcherConclusionBudgetMs?: number;
  /**
   * Whether the vendor's API host can be reached, asked by the network-resume
   * loop (engine/network-resume.ts). REQUIRED, with no default: a real session
   * probes the configured API host (`main.ts`), `--fake` and every suite probe
   * nothing real, and a default here would be a network call a suite could
   * reach by forgetting to name one.
   */
  readonly probeApiReachable: ReachabilityProbe;
  /** Injected so a suite drives the network-resume loop without a clock. */
  readonly networkResumeScheduler?: KeepaliveScheduler;
  /**
   * The network-resume probe interval and give-up window, when something
   * overrode the module constants. `main.ts` fills these ONLY for a `--fake`
   * process; a real session always probes every five seconds for thirty
   * minutes (engine/network-resume.ts).
   */
  readonly networkResumeIntervalMs?: number;
  readonly networkResumeWindowMs?: number;
  /** Injected so a suite drives the vendor-error retry without a clock. */
  readonly vendorErrorRetryScheduler?: KeepaliveScheduler;
  /**
   * End the process, once the session has been stood down.
   *
   * `KillSession` is a PROCESS-LEVEL verb: the session it ends is the only one
   * this shim will ever serve, so a shim that tore the session down and kept
   * serving would hold its socket, its workspace lock and its vendor account
   * against the next spawn. The engine cannot exit by itself, though — the
   * response has to reach the daemon first — so it hands the decision, and the
   * exit CODE, to `main.ts`, which ends the process once the daemon hangs up.
   *
   * Unset in a suite that drives the engine directly, where the process is the
   * test runner and must survive.
   */
  readonly endProcess?: (exitCode: number, how?: SessionLeft) => void;
  /**
   * Where the session's vendor child is held, outside this shim
   * (sdk/held-child.ts). Unset under `--fake`, whose vendor is no process, and
   * in a suite that drives a scripted query.
   */
  readonly holdVendorChild?: HolderPlace;
  /** The shape of the state this build hands over and takes (engine/carry.ts); unset when it was never bundled. */
  readonly carryShape?: string;
  /** How long a detach looks for an instant to happen at ({@link DETACH_BUSY_BOUND_MS}). */
  readonly detachBusyBoundMs?: number;
}

/**
 * One open `WatchAgent` tail, held so the teardown can conclude it.
 */
interface OpenWatcher {
  readonly agent: conversationv1.AgentId;
  readonly page: AgentPageSession;
  /** Resolves when the handler's stream has finished, however it finished. */
  readonly ended: Promise<void>;
}

/** One open `WatchBash` stream, held so the teardown can wait for its terminal. */
/** A prompt sent to join the send slot's turn, waiting for the vendor to decide its fate. */
export interface Join {
  readonly turn: OpenTurn;
  readonly prompt: conversationv1.AgentPrompt;
  /** The send slot's turn it waits to join. */
  readonly into: OpenTurn;
}

interface OpenBashWatcher {
  readonly work: conversationv1.DetachedWorkId;
  /** Resolves when the handler's stream has finished, however it finished. */
  readonly ended: Promise<void>;
}

/** A query a rollback restarted, while the rollback waits on its boot. */
interface RollbackBoot {
  /** Bound when the query is created, before its message loop reads anything. */
  query: QueryLike | undefined;
  /** The error result the vendor answered its boot with, in its words. */
  refusal: string | undefined;
  /** Settles with how the query's stream ended, once it has. */
  readonly ended: Settleable<string>;
}

/** How a restarted query's boot went. */
type BootOutcome =
  | { readonly kind: "booted" }
  | { readonly kind: "refused"; readonly vendorMessage: string }
  | { readonly kind: "failed"; readonly detail: string };

/**
 * How a start in flight settled, as a later start that waited for it is told:
 * it opened the session, it answered a refusal, or it threw.
 */
type StartSettlement = "started" | "refused" | "failed";

/**
 * How long the teardown waits for ONE of its bounded stages to finish.
 *
 * A LAST RESORT: a tail ends on its own the moment it has served the book's
 * head, and the vendor's message loop ends the moment its query is closed.
 * This only bounds a party that stopped answering, so it cannot keep a killed
 * shim alive forever.
 *
 * IT IS SIZED AGAINST THE DAEMON'S STAND BOUND, NOT AGAINST ITSELF. The whole
 * teardown runs INSIDE the daemon's `KillSession` call, which
 * `drain.DefaultStandBound` (7s) gives up on; a per-stage budget large enough
 * that the daemon's bound fires first would mean the shim's own last resort
 * can never be reached, and the daemon would report a shim as leaked while it
 * was still legitimately working. The teardown spends at most FIVE of these
 * back to back -- the vendor's interrupt and per-task stops, the message
 * loop's end, then, per agent, the book-head read and the tail's own end, then
 * the bash tails -- and the daemon's `shimTeardownWorstCase` is that sum:
 * 5 x 1s = 5s, inside its stand bound.
 *
 * MEASURED: a forced `KillSession` on a session parked at an OPEN permission
 * ask, with a `WatchAgent` tail standing, concluded in 9ms in the shim's own
 * integration harness, and the whole daemon-side stop it sits inside measured
 * 9ms p50 / 15ms max across 104 e2e runs at -parallel 8 and -parallel 32. One
 * second is a hundred times that, so nothing healthy can reach this bound.
 */
const WATCHER_CONCLUSION_BUDGET_MS = 1_000;

/**
 * The LAST-RESORT bound on a child that answers NOTHING AT ALL.
 *
 * STARTSESSION ALWAYS ANSWERS, and six things settle it: the PROVEN-LIVE
 * SIGNAL (one control round-trip, {@link LIVE_SIGNAL_TIMEOUT_MS}); `init`, when
 * a vendor still announces one before that; a hook that BLOCKS before either
 * (which has blocked the session's own opening); a `result` carrying `is_error`
 * (the vendor refusing the opening in its own words); the query ENDING before
 * either (a child that exited, a stream that ended, an iterator that threw); or
 * this bound.
 *
 * SO THIS BOUND IS FOR SILENCE, AND ONLY SILENCE — and after the live signal
 * landed it is silence of a kind the round-trip's own bound already catches,
 * which leaves this for the one case that has no bound of its own: a
 * `createQuery` that returned a child which then answers neither the control
 * request nor anything else, so nothing ever resolves or rejects. Every
 * conclusive answer is relayed the instant it lands, because waiting a bound
 * out on an answer already in hand is what let the DAEMON's 60s bound fire
 * first and name the shim instead of the vendor.
 *
 * Sized under that daemon bound on purpose: the shim knows WHY the start failed
 * and the daemon does not, so the shim must be the one that answers first.
 */
export const INIT_TIMEOUT_MS = 45_000;

/**
 * How long one control round-trip may take before the start is refused.
 *
 * THE START SETTLES ON A PROVEN-LIVE SIGNAL, NOT ON `init`. Grounded 2026-09-13
 * against claude 2.1.220 AND 2.1.270, driven exactly as this shim drives them
 * (`--input-format stream-json`): the child emits NO `system:init` until a
 * first user turn reaches it, while answering control requests
 * (`supportedModels`, `supportedCommands`, `setPermissionMode`) in ~300ms
 * throughout. A start that waited for `init` before it would accept a prompt
 * therefore deadlocked on every real session and failed at the 45s bound.
 *
 * ONE ROUND-TRIP IS THE WHOLE PROOF: a child that answers a control request is
 * spawned, connected, and taking work — which is exactly what "a prompt can be
 * accepted" means, and what `endpoint_start_session.proto` says this verb
 * resolves on. `supportedModels()` is the one chosen because the opening has to
 * make it anyway: its answer IS `SessionStarted.model_catalog`, so the proof
 * costs no extra call.
 *
 * SIZED FROM THE ANSWERS UNDER REAL LOAD, per the timeout rule (two to three
 * times the healthy worst case). It was 3s, ten times an idle host's ~300ms,
 * and under the host's ordinary load that refused healthy children. Measured
 * 2026-11-23 over 72h of this host's shim logs (`answered_ms` of every proven
 * start, 1,978 of them): p50 390ms, p90 1.9s, p99 10.6s, max 23.8s. At 3s,
 * 7.9% of first starts were refused (156 of 1,979), and the retries showed the
 * children were slow, not wedged: 71 answered at the 6s bound (p50 4.1s), 57
 * at 12s (p50 7.4s), 26 at 24s (p50 13.1s). Every refusal killed a child
 * seconds from answering and cold-started another, which loaded the host
 * further. 25s is about 2.4 times the p99. A child silent past it is still
 * reported well inside the daemon's 60s start bound, and one silent past every
 * doubling meets {@link INIT_TIMEOUT_MS}.
 */
export const LIVE_SIGNAL_TIMEOUT_MS = 25_000;

/**
 * The liveness bound a start gives the vendor after MISSES starts in a row the
 * bound refused: BASE doubled for each, up to CAP (the init bound). See
 * the session's liveSignalBoundMs for why it grows.
 */
export function liveSignalBound(baseMs: number, capMs: number, misses: number): number {
  const cap = Math.max(baseMs, capMs);
  return Math.min(baseMs * 2 ** misses, cap);
}

/**
 * How many pre-`init` vendor messages a failed start names in its own record.
 *
 * A START THAT FAILS SAYS WHAT THE VENDOR DID SAY. The grounded case
 * (2026-09-13, workspace 2b81f45a724642ef) waited the whole bound out with two
 * messages already in hand — a `SessionStart:resume` hook that started and then
 * SUCCEEDED — and nothing in any log said so, so the only way to learn what the
 * vendor had emitted was to decode the store's frames by hand. The kinds are
 * bounded because the list is a diagnosis, not a transcript: everything else the
 * vendor emitted is on the record plane already, bar the hook records, which
 * are never stored (convert/hooks.ts) and are logged as they are folded.
 */
const PRE_INIT_KINDS_KEPT = 24;

/**
 * How much of the vendor child's stderr a failed start may quote.
 *
 * The CLI names its own refusals there — "No conversation found with session ID
 * ..." is the shape this exists for — and that text is the ONE thing that turns
 * "the vendor did not send its init message" into an answer the reader can act
 * on. Bounded: a chatty child must not push a refusal detail past what any
 * consumer will render.
 */
const VENDOR_STDERR_KEPT = 2_000;

/**
 * The component name the log sink's own fault and degraded window carry.
 *
 * PERMANENT BY NATURE. Nothing restores a lost record, so this component has
 * no recovery path and is the one fault meant to stand for the shim's life.
 */
const LOG_SINK_COMPONENT = "log-sink";

/**
 * ONE COMPONENT PER OPERATION THAT CAN FAULT, and why that matters.
 *
 * A recovery is stated per COMPONENT — `SessionPushes.resolveComponent` clears
 * every standing fault a component holds — so a component shared by several
 * operations makes one of them succeeding clear another's fault. Every
 * fault-raising operation here therefore has its own name, and two names are
 * shared ONLY where the operation genuinely is the same one: both readers of
 * the record's open obligations answer to {@link LIVE_WORK_COMPONENT}, because
 * either of them answering proves the store is reading again.
 *
 * The one component with NO recovery is {@link VENDOR_QUERY_COMPONENT}: a query
 * this process lost is not restarted by this process, so its fault is
 * permanent for the session by design rather than by omission.
 */
const VENDOR_QUERY_COMPONENT = "vendor-query";
/** The context-usage probe: transient, recovered by the next sample. */
const CONTEXT_USAGE_COMPONENT = "vendor-context-usage";
/** The account's plan-usage read: transient, recovered by the next read. */
const PLAN_USAGE_COMPONENT = "vendor-plan-usage";
/** The mcp health probe: transient, recovered by the next probe. */
const MCP_STATUS_COMPONENT = "vendor-mcp-status";
/** The applied-effort read: transient, recovered by the next read. */
const EFFORT_COMPONENT = "vendor-applied-effort";
/** The model catalog read: transient, recovered by a later StartSession's read. */
const MODEL_CATALOG_COMPONENT = "vendor-model-catalog";
/** The slash-command catalog read: transient, recovered by the next read. */
const COMMAND_CATALOG_COMPONENT = "vendor-command-catalog";
/** Reading the record's open obligations: transient, recovered by any later read. */
const LIVE_WORK_COMPONENT = "store-live-work";
/** The shim's own keep-alive prompt: transient, recovered by the next beat. */
const KEEPALIVE_COMPONENT = "shim-engine-keepalive";
/**
 * The Remote Control bridge put back in force on a new vendor process:
 * recovered by the next one that takes, or by a SetSessionRemoteControl.
 */
const REMOTE_CONTROL_COMPONENT = "vendor-remote-control";

/**
 * How many prompts typed on claude.ai may wait for the turn they open.
 *
 * A remote prompt's echo arrives at its turn's start, and the turn's first
 * reply follows it at once; two waiting at the same moment are a batch the
 * vendor merged. More than this waiting with no turn ever starting is an
 * invariant break, recorded at ERROR, and the oldest is dropped so the wait
 * stays constant-size.
 */
const REMOTE_PROMPTS_WAITING_BOUND = 16;

/** A prompt typed on claude.ai, as its echo stated it (engine/replays.ts). */
export interface RemotePrompt {
  readonly uuid: string;
  readonly said: conversationv1.UserSaid;
  /** The echo itself: the transcript record the prompt is filed as. */
  readonly message: SdkUserMessageReplay;
}

/** What one keep-alive beat did: submitted, or why not. */
type KeepaliveBeatOutcome =
  | { readonly kind: "sent" }
  | { readonly kind: "noQuery" }
  | { readonly kind: "busy"; readonly detail: string }
  | { readonly kind: "failed"; readonly detail: string };
/**
 * The keep-alive REWIND: its own name, recovered by the next rewind that lands.
 *
 * Not {@link KEEPALIVE_COMPONENT}: a beat succeeding says nothing about whether
 * the vendor will resume at the anchor, and sharing the name would let one
 * clear the other's fault.
 */
const KEEPALIVE_REWIND_COMPONENT = "shim-engine-keepalive-rewind";
/**
 * THE NETWORK: unreachable from this machine, raised by any request that
 * failed below an answer and recovered by the next that reaches the vendor
 * (engine/network-reach.ts).
 */
const NETWORK_COMPONENT = "network";

/**
 * How long a stopped turn waits for the vendor's stop result before the shim
 * concludes it itself (`armStopBound`). THE ONE BOUNDED WAIT every stop of an
 * open turn takes: KillTurn's, forced or not, and the rollback's, which shares
 * KillTurn's interrupt.
 *
 * MEASURED from production logs 2026-11-16 through 2026-12-14: kill to the
 * interrupted terminal, 7 samples, median 5 ms, worst 63 ms. The bound is
 * three times the worst.
 *
 * A VENDOR THAT NEVER ANSWERS A STOP left the turn in flight on the daemon with
 * nothing to end it (container-sidebar-overhaul, 2026-12-14: a turn stopped at
 * 21:01:24 stood until the next daemon boot closed it as orphaned at 21:23).
 */
const STOP_RESULT_BOUND_MS = 200;

/**
 * How long a replaced query's vendor child may take to EXIT before its
 * replacement is spawned (`replaceQuery`).
 *
 * ONE VENDOR PROCESS WRITES THE TRANSCRIPT AT A TIME. A closed child is not
 * done with the file: on its way out it re-appends the session's metadata,
 * the `last-prompt` checkpoint among it, and the next child's loader starts
 * its chain at that checkpoint unless the file's last row descends from it
 * (claude 2.1.311's transcript loader). A replacement spawned before the old
 * child exited loaded the checkpoint the child BEFORE it had left: on
 * 2026-12-03 a second rollback one second after a first resumed on the branch
 * the first had dropped, so its fork point was not on it ("No message found
 * with message.uuid of ..."), and the vendor refused the cut.
 *
 * SIZED ON THE SDK'S OWN ESCALATION. Measured 2026-12-03 on this host: a
 * closed child exits on its own (exit 0) 125-254ms after `close()` (5 runs).
 * The SDK gives it 2s before SIGTERM and SIGKILLs it 5s after that, so no
 * child outlives 7s; this bound is twice that, and reaching it means the
 * process could not be killed.
 */
const VENDOR_EXIT_BOUND_MS = 14_000;
/** The slowest healthy exit of a closed vendor child measured ({@link VENDOR_EXIT_BOUND_MS}). */
const VENDOR_EXIT_MEASURED_MS = 254;

/** What a message loop's read answers when the shim let its query go first. */
const LOOP_STOPPED: unique symbol = Symbol("the shim let the query go");

/** How the session left the process that is ending: ended with it, gone on to another shim, or never taken over from one. */
export type SessionLeft = "killed" | "handed_over" | "attach_failed";

/** The engine, plus the hooks tests and main.ts drive it with. */
export interface SessionEngine extends Engine {
  /** Feed one SDK message through the whole session path. Used by the loop and by tests. */
  onSdkMessage(message: SdkMessage): Promise<void>;
  /** The WatchSession fan-out, for a caller that needs to observe pushes. */
  readonly pushes: SessionPushes;
  /**
   * Collapse all outstanding keep-alive turns back to the last real record.
   *
   * The manual counterpart of the per-cycle rewind (see engine/keepalive.ts),
   * reached from `main.ts`'s SIGUSR2 handler. A safe no-op when nothing is
   * owed or no session is bound.
   */
  resetKeepalives(): Promise<void>;
}

/**
 * The refusal for a claim this shim's own lock holder FAILED: it could not be
 * spawned, died before holding the lock, answered wrongly, or never answered.
 * Nobody is known to own the conversation, so this is never
 * `conversation_owned`; locks.ts has already recorded the defect at ERROR.
 */
function lockHolderUnavailable(err: LockHolderUnavailableError): shimv1.StartSessionResponse {
  return startSessionRefused(
    { kind: "lockHolderUnavailable", binary: err.binary, how: err.how },
    `this shim's lock helper ${err.binary} ${describeLockHolderHow(err.how)}; ` +
      `no other process is known to own this conversation`,
  );
}

export function createEngine(deps: EngineDeps): SessionEngine {
  const workspaceKey = workspaceLockKey(deps.env.cwd);
  const identityStore =
    deps.identityStore ?? createAgentIdentityStore(deps.env.stateDir, workspaceKey, deps.nowMs);
  const acquireLock = deps.acquireLock ?? acquireSessionLock;
  const acquireWorkspace = deps.acquireWorkspaceLock ?? acquireWorkspaceLock;
  /** The instant BOTH cold-gate sites judge a transcript at. */
  const coldNowMs = (): number => deps.nowMs() + (deps.coldGateLaterMs ?? 0);
  const pushes = new SessionPushes(deps.nowMs, deps.runtime.shimBuildSha);
  /** The compaction the live session is in (see CompactionTracker). */
  const liveCompaction = compactionTracker();
  // THE CADENCE SPARES LIVE DETACHED WORK: every flip of the live set between
  // empty and not re-arms it (engine/keepalive.ts, KeepaliveCadence).
  const live = new LiveWorkTable(() => cadence?.detachedWorkChanged());
  /** Each detached shell run's start row, for `WatchBash`'s durability barrier. */
  const shellRunStarts = new ShellRunStarts();
  const foreground = new ForegroundUnitTable();
  /** The main agent's items of the turn in flight still open, for a re-announcement. */
  const openActivity = new OpenActivity(deps.nowMs);
  const rewind = new KeepaliveRewind();
  /** Where a fork of this conversation would end (engine/fork-point.ts). */
  const forkPoints = new ForkPointTracker();
  /**
   * WHICH VENDOR MESSAGES THE KEEP-ALIVE PRODUCED. Asked once per message in
   * {@link onSdkMessage}; its answer is the tag every row and push of that
   * message carries (engine/keepalive.ts).
   */
  const keepaliveScope = new KeepaliveScope();
  /**
   * THE SHIM'S PERFORMANCE COUNTERS (engine/measurements.ts): every prompt's
   * first vendor reply is timed by the send ledger below, and every watch
   * carries the figures as its measurements frames.
   */
  const measurements = new Measurements(deps.nowMs, processHeap, deps.env.configDir);
  if (deps.eventLoopSampling !== undefined) {
    const { wait, monoMs, signal } = deps.eventLoopSampling;
    void sampleEventLoop(measurements, wait, monoMs, signal);
  }
  /**
   * WHICH SEND EACH VENDOR TURN ANSWERS (engine/sends.ts, ruled 2026-09-28).
   * Every send is registered here under the client uuid it carries before it
   * is pushed, and every vendor message is attributed by the vendor's echo of
   * that uuid, once, in {@link onSdkMessage}. Arrival order attributes nothing.
   */
  const sends = new SendLedger((_send, seconds) => measurements.observeFirstOutput(seconds));
  /** THE SILENCE BETWEEN VENDOR MESSAGES while a prompt runs (engine/update-gaps.ts). */
  const updateGaps = new UpdateGaps((seconds) => measurements.observeUpdateGap(seconds), () => performance.now());
  /**
   * WHETHER THE VENDOR'S SERVERS HAVE ANSWERED THE TURN'S CURRENT REQUEST
   * (engine/response-wait.ts), pushed as the `response_wait` level.
   */
  const responseWait = new ResponseWait((turn, awaiting) => {
    LOGGER.debug({ turn_id: turn, awaiting }, "the turn's request to the vendor changed its wait; the level was pushed");
    pushes.push(
      create(conversationv1.SessionUpdateSchema, {
        update: {
          case: "responseWait",
          value: create(conversationv1.SessionResponseWaitSchema, {
            turn: create(conversationv1.TurnIdSchema, { value: turn }),
            state: awaiting
              ? { case: "awaiting", value: create(conversationv1.SessionResponseWaitAwaitingSchema, {}) }
              : { case: "answered", value: create(conversationv1.SessionResponseWaitAnsweredSchema, {}) },
          }),
        },
      }),
    );
  });
  /**
   * EVERY UUID THE SHIM SENT UNDER (engine/replays.ts): the vendor echoes each
   * send under `--replay-user-messages`, and an echo of one of these is
   * dropped before anything else reads it.
   */
  const ownSends = new OwnSends();
  /**
   * THE SESSION'S REMOTE CONTROL BRIDGE (engine/remote-control.ts): what the
   * daemon last asked for that the vendor accepted, put back in force on every
   * vendor process the session opens.
   */
  const remoteControl = new RemoteControl();
  /**
   * THE QUERY OWED ITS BRIDGE ONCE THE NETWORK IS RESTORED: its put-back was
   * refused while the API could not be reached ({@link reapplyRemoteControl}),
   * and the network fault's resolution asks again
   * ({@link putBackBridgeOwedToNetwork}). Absent when nothing is owed. A
   * query replaced meanwhile is asked nothing: {@link RemoteControl.reapply}
   * answers only the live query, and the new one was put back on its own.
   */
  let bridgeOwedToNetwork: QueryLike | undefined;
  /**
   * THE PROMPTS TYPED ON claude.ai WAITING FOR THEIR TURN: each echoed while no
   * vendor turn was running, so the turn it opens (or the send's turn it joins)
   * is not yet known. Spent by the next attributed frame
   * ({@link adoptVendorTurn}, {@link foldWaitingRemotePrompts}).
   */
  let remotePromptsWaiting: RemotePrompt[] = [];
  /**
   * The peer sends awaiting the vendor's word that it queued them
   * (engine/peer-send.ts): an agent's prompt is accepted only once the vendor
   * has queued it, and refused when the vendor holds it.
   */
  const peerAdmissions = new PeerAdmissions(deps.peerAdmissionBudgetMs ?? PEER_ADMISSION_BUDGET_MS);
  /** The minter of the keep-alive send's client uuid, which the vendor echoes back. */
  const newUuid = deps.newUuid ?? randomUUID;
  /** The minter of a fresh conversation's vendor session id. */
  const mintSessionId = deps.mintVendorSessionId ?? mintVendorSessionId;
  /**
   * EVERY OTHER SEND'S CLIENT UUID IS ITS TURN'S PROMPT UUID, derived from the
   * turn id (`StartTurnRequest.turn`), so the prompt's transcript record can be
   * found from the turn id alone (RollBackSession).
   */
  const promptUuid = deps.promptUuid ?? promptVendorUuid;
  /**
   * THE ONE NETWORK-RESUME STATE of this process, and its one probe loop
   * (engine/network-resume.ts). Fed every SDK message; delivers through
   * {@link deliverNetworkResume}; stopped with the session.
   */
  const networkResume = new NetworkResume({
    probe: deps.probeApiReachable,
    deliver: (prompt) => deliverNetworkResume(prompt),
    nowMs: deps.nowMs,
    scheduler: deps.networkResumeScheduler ?? REAL_SCHEDULER,
    // THE WAITS RIDE THE SESSION STREAM: the set is a replayed level
    // (engine/pushes.ts), each outcome an event.
    emit: (update) => {
      pushes.push(update);
    },
    // THE SAME LOOP RESOLVES THE NETWORK FAULT once the API answers it, so an
    // idle session whose last request failed is not faulted until its next;
    // the answer fires the retry that waited for the network (the latch), and
    // a vendor-error retry waiting out its interval is made at once.
    recovered: () => {
      pushes.resolveComponent(NETWORK_COMPONENT, 0);
      vendorErrorRetry.networkRecovered();
      putBackBridgeOwedToNetwork("the API answered the reachability probe");
    },
    // A PROBE THAT CANNOT REACH THE API while a request stands unanswered
    // stands the network fault, as a request that failed below an answer does.
    unreachable: (detail) => noteNetworkReach({ kind: "unreachable", detail }),
    ...(deps.networkResumeIntervalMs === undefined ? {} : { intervalMs: deps.networkResumeIntervalMs }),
    ...(deps.networkResumeWindowMs === undefined ? {} : { windowMs: deps.networkResumeWindowMs }),
  });
  /**
   * THE ONE VENDOR-ERROR RETRY STATE of this process
   * (engine/vendor-error-retry.ts). Fed every non-keep-alive SDK message and
   * every non-keep-alive turn's terminal; delivers through
   * {@link deliverShimPrompt}; told when a StartTurn opens; stopped with the
   * session.
   */
  const vendorErrorRetry = new VendorErrorRetry({
    deliver: (prompt) => deliverShimPrompt(prompt, VENDOR_ERROR_RETRY_SOURCE),
    // THE SCHEDULE RIDES THE SESSION STREAM as a replayed level
    // (engine/pushes.ts), so the footer counts down to the next retry.
    state: (stated) => {
      pushes.push(vendorErrorRetryUpdate(stated));
    },
    standing: (stands) => {
      retryOwed = stands;
      refreshVendorActivity(stands ? "a vendor-error retry is owed" : "the vendor-error retry chain ended");
    },
    readLimits: () => [...rateLimitReadings.values()],
    // A RETRY WAITING FOR THE NETWORK waits on the fault this session's one
    // door stands and resolves (noteNetworkReach), so it is fired by the same
    // resolution that clears the fault, whichever way it comes.
    network: {
      faultStands: () => networkResume.faultStands(),
      standFault: (detail) => noteNetworkReach({ kind: "unreachable", detail }),
    },
    nowMs: deps.nowMs,
    scheduler: deps.vendorErrorRetryScheduler ?? REAL_SCHEDULER,
  });

  /**
   * The vendor's skill set gone stale on disk, once the watch first saw a
   * change, and never withdrawn: only a new vendor process loads the current
   * set, and the daemon answers the statement by replacing this shim.
   */
  let skillsStale: conversationv1.SessionSkillsChanged | undefined;
  /**
   * The watch on the directories the vendor loads its skills from, armed by
   * StartSession BEFORE the vendor query is created: a change after the vendor
   * loaded its skills is then always seen, and one before is in what it
   * loaded, so no change can fall between the two.
   */
  const skillWatch = new SkillSetWatch(
    skillDirsOf(deps.env.configDir, deps.env.cwd),
    deps.skillWatchFs ?? REAL_SKILL_WATCH_FS,
    (changed) => noteSkillsChanged(changed),
  );

  /**
   * A change on a skills directory the vendor loads from: the first one makes
   * the set stale and states it; a later one only adds to the record, since
   * the replacement owed is already asked for.
   */
  function noteSkillsChanged(changed: string): void {
    const context = { changed, vendor_session_id: identity?.vendorSessionId ?? "" };
    if (skillsStale !== undefined) {
      LOGGER.debug(context, "another change to the vendor's skills; the replacement is already owed");
      return;
    }
    skillsStale = create(conversationv1.SessionSkillsChangedSchema, { paths: [changed] });
    LOGGER.info(
      context,
      "the vendor's skill set changed on disk; the vendor loaded its skills at its start, so the session is owed a new vendor process at its next idle point",
    );
    pushes.push(create(conversationv1.SessionUpdateSchema, { update: { case: "skillsChanged", value: skillsStale } }));
  }

  let identity: SessionIdentity | undefined;
  /**
   * The identity a FAILED start already recorded rows under, if there is one.
   *
   * A start that never reached a query leaves nothing behind and is abandoned
   * whole. A start the vendor DID open and then refused — a `SessionStart` hook
   * that blocks the opening is the live case — has already had its messages
   * converted and written, so the record plane carries this conversation under
   * this name. The name and the file that persists it therefore STAND, and the
   * retry must reuse them rather than mint a second identity for one book.
   */
  let recordedOriginalVendorSessionId: string | undefined;
  let releaseLock: LockRelease | undefined;
  let releaseWorkspaceLock: LockRelease | undefined;
  let query: QueryLike | undefined;
  /**
   * THE QUERIES THIS SESSION CLOSED ITSELF, so a vendor read cut short by one
   * is told from a vendor that failed (engine/vendor-probe.ts). Every close
   * of the main query goes through `closeQuery`.
   */
  const closedQueries = new WeakSet<QueryLike>();
  function closeQuery(closing: QueryLike): void {
    closedQueries.add(closing);
    closing.close();
  }
  /**
   * EACH SESSION QUERY'S VENDOR CHILD: whether it was spawned, and its end.
   * Registered by `startQuery`, awaited by `replaceQuery` through
   * {@link awaitChildExit}.
   */
  const childOf = new WeakMap<QueryLike, VendorChild>();
  /**
   * Wait for the vendor child of REPLACED, which was just closed, to exit:
   * until it has, it may still write the transcript the next child loads
   * ({@link VENDOR_EXIT_BOUND_MS}). A query whose child was never spawned (the
   * mocked vendor has none) owes no end. A child that outlives the bound is a
   * process that could not be killed: recorded and thrown, never waited past.
   */
  async function awaitChildExit(replaced: QueryLike): Promise<void> {
    const child = childOf.get(replaced);
    if (child === undefined || !child.spawned) return;
    const boundMs = deps.vendorExitBoundMs ?? VENDOR_EXIT_BOUND_MS;
    const startedMs = performance.now();
    try {
      const exit = await withinBound(child.ended.promise, boundMs, "the replaced vendor child's exit");
      LOGGER.debug(
        { waited_ms: Math.round(performance.now() - startedMs), vendor_exit_code: exit.code ?? -1, vendor_exit_signal: exit.signal ?? "" },
        "the replaced vendor child exited; its replacement may load the transcript",
      );
    } catch (err) {
      const detail = err instanceof Error ? err.message : String(err);
      LOGGER.error(
        { bound_ms: boundMs, expected_ms: VENDOR_EXIT_MEASURED_MS, outcome: "child_outlived_bound", detail },
        "the replaced vendor child did not exit; no replacement is spawned beside it",
      );
      throw new Error(`shim session: the replaced vendor child did not exit within ${boundMs}ms: ${detail}`, { cause: err });
    }
  }
  function closedBySession(asked: QueryLike): boolean {
    return closedQueries.has(asked);
  }
  let abort: AbortController | undefined;
  /**
   * THE LIVE QUERY'S RELEASE, fired only by the shim (`letQueryGo`) and
   * watched only by its message loop. It is not the SDK's abort controller:
   * the SDK may abort that one itself when the vendor exits, and a loop that
   * stopped on it left unread the vendor's last words (an opening's error
   * result) that were already on their way.
   */
  let release: AbortController | undefined;
  let prompts: PromptQueue | undefined;
  /**
   * THE SEND SLOT: the one turn whose send the shim has pushed or is pushing —
   * a daemon's StartTurn, the network-resume prompt, or the shim's own
   * keep-alive. Written ONLY through {@link setOpen}.
   */
  let open: OpenTurn | undefined;
  /**
   * THE TURN THE VENDOR STARTED ON ITS OWN, adopted beside the send slot.
   *
   * A hand-back or a task notification makes the vendor run a turn no send
   * asked for, and the send ledger says so by its first reply naming no send.
   * It is NOT the send slot's: a send may be open beside it — the shim's
   * keep-alive, or a daemon's StartTurn that landed in the vendor's queue the
   * instant before the vendor started its own turn — and each turn's frames
   * are told apart by the vendor's echo, never by which one is "open". So a
   * StartTurn is never refused because of it: the prompt is delivered, and the
   * vendor either runs it after this turn or folds it in (engine/sends.ts).
   * It closes on its own result, or when a send it folded in absorbs it.
   */
  let adopted: OpenTurn | undefined;
  /**
   * THE PROMPTS WAITING TO JOIN THE SEND SLOT'S TURN
   * (`StartTurnRequest.join_running_turn`), in the order they were pushed:
   * each pushed into the vendor's input while `into` runs, its row not yet
   * written because its fate is not yet known. Every one waits on the SAME
   * `into`, the send slot's turn. Each leaves by exactly one of two doors:
   *   - FOLDED: a frame of the running turn names its send among the ones the
   *     turn consumed, and its row is written there with `folded_into`
   *     ({@link noteJoinFolded});
   *   - ITS OWN TURN: `into` leaves the send slot first, however it leaves,
   *     and the FIRST waiting prompt takes the slot as the turn the vendor
   *     runs next ({@link openJoinAsOwnTurn}). The rest then wait to join
   *     that turn: the vendor runs every prompt still queued as one batch,
   *     so they are folded into it (engine/sends.ts, a prompt batch).
   */
  let joins: Join[] = [];
  /**
   * HOW the person commanded the last stop issued on the main thread, held for
   * the stopped turn's terminal (`KillTurnRequest.commanded_by`; `command` is
   * undefined when the caller stated none).
   *
   * THE NEXT MAIN-THREAD RESULT CONSUMES IT, whatever its outcome: that result
   * is the stopped turn's terminal. It is not keyed by the fold's turn because
   * the kill clears the turn slot before the vendor's stop result arrives. A
   * real turn opening retires one never consumed, so a stop can never be
   * attributed to a later turn.
   */
  let stopCommand:
    | { readonly turn: conversationv1.TurnId; readonly command: conversationv1.AgentInterruptedByUser | undefined }
    | undefined;
  /**
   * The error of a compaction that failed in the open main-thread turn, held
   * until that turn's result is folded (the terminal then states the failure,
   * convert/terminals.ts) or a real turn opens.
   */
  let failedCompactionError: string | undefined;
  /** Settled when the held {@link stopCommand} retires: the stopped turn's terminal was written. */
  let stopRetired: Settleable<void> | undefined;
  /**
   * THE BOUNDED WAIT for the held {@link stopCommand}'s result, armed once the
   * stopped turn left its slot ({@link armStopBound}); undefined when none
   * runs. Cleared whenever the stop command retires.
   */
  let stopBound: { readonly turn: string; readonly timer: ReturnType<typeof setTimeout>; readonly issuedAtMs: number } | undefined;
  /**
   * THE STOPPED TURNS THE SHIM CONCLUDED ITSELF, whose vendor stop result, if it
   * ever comes, is dropped rather than written as a second terminal
   * ({@link dropLateStopResult}). Cleared when a real turn opens, so it stays
   * small.
   */
  const stopConcluded = new Set<string>();
  /**
   * THE ROLLBACK IN PROGRESS, from its first step until its restart has
   * settled. While it stands the keep-alive does not beat and the network
   * resume does not deliver: either would send onto a query the rollback is
   * about to replace.
   */
  let rollingBack = false;
  /**
   * THE RESTART A ROLLBACK ANSWERED BEFORE, settling; resolved when none is
   * under way. RollBackSession answers once its cut is made and restarts the
   * vendor at the fork point behind the answer (a vendor boot, some 1.7s,
   * measured 2026-10-16), so every call that needs the vendor waits on this
   * first (`afterRestart`): none can reach a query that is being replaced.
   * Undefined when no restart is under way. It never rejects.
   */
  let restartSettling: Promise<void> | undefined;
  /** The verbs running now, by name: a detach waits for each, since its answer is owed from here. */
  const verbsRunning = new Map<symbol, string>();
  /**
   * WHAT THE ENGINE STARTED AND AWAITS NOWHERE ELSE, by name. A detach waits
   * for each: its continuation would write into a session this shim let go.
   */
  const backgroundRunning = new Map<symbol, string>();
  /** Run WORK, which nothing awaits, as background work named WHAT. WORK never rejects. */
  function inBackground(what: string, work: Promise<void>): void {
    const key = Symbol(what);
    backgroundRunning.set(key, what);
    void work.finally(() => backgroundRunning.delete(key));
  }
  /** The most recent rollback's settle, restated on every new session watch. */
  let lastRollbackSettled: conversationv1.SessionRollbackSettled | undefined;
  /**
   * THE RESTARTED QUERY'S BOOT, while a rollback waits on it.
   *
   * The vendor judges a truncating resume at BOOT (`resumeDropsTurn`'s guard
   * runs while the CLI loads the conversation, before it serves anything), and
   * a refusal is an error `result` followed by the child exiting. Both belong
   * to the rollback, never to the session: the result is held here instead of
   * folded (it would read as a vendor-started turn failing), and the query's
   * end settles {@link RollbackBoot.ended} instead of losing the session.
   */
  let rollbackBoot: RollbackBoot | undefined;
  /**
   * EVERY TURN OF THIS WORKSPACE THAT WAS ROLLED BACK: the daemon's list a
   * resume carried (`StartSessionResume.rolled_back_turns`), plus the dropped
   * turns of every rollback landed since. The vendor never rewrites its
   * transcript, so until the next send appends past a fork point the file's
   * tail still sits on the dropped branch; the ONE rule that ends the live
   * conversation before such a turn's prompt (engine/rollback.ts,
   * `readLiveChain`) reads this, wherever the conversation is resumed or a
   * rollback planned. Nothing ever clears it: a branch the next prompt starts
   * holds none of these prompts.
   */
  const rolledBackTurns = new Set<string>();
  /**
   * THE BOOKS THIS CONVERSATION INHERITED ITS PAST FROM, nearest parent first,
   * as the daemon stated them at the last resume
   * (`shim.v1.StartSessionResume.inherited_books`); empty for a fresh start
   * and for a conversation that is no fork.
   */
  let inheritedBooks: readonly conversationv1.AgentId[] = [];
  /**
   * Settled the moment the shim's own turn now in the send slot — its
   * keep-alive, or the network-resume prompt — leaves it.
   *
   * Minted lazily by the first `StartTurn` that has to wait behind it, and
   * one per such turn however many ask, so an expired wait leaves nothing
   * behind to grow.
   */
  let shimTurnEnd: Settleable<void> | undefined;
  let effectiveModel = "";
  /**
   * The session's profile, fixed by StartSession and carried by every query the
   * session opens. Undefined only before the first StartSession.
   */
  let profile: SessionProfile | undefined;
  /**
   * Whether the vendor compacts a full context on its own: the profile's at
   * StartSession (unset is on), then whatever SetSessionAutoCompaction last
   * recorded. Every query the session opens starts under it (`openQuery`).
   */
  let autoCompaction: AutoCompaction = "on";
  /**
   * The mode in force. `auto` IS THE UNSTATED MODE (owner ruling 2026-09-14):
   * a `StartSession` that names no mode, fresh or resume, runs under the classifier-gated `auto` rather than the
   * vendor's own `default`. The gate is kept either way — `auto` decides each
   * ask with a model instead of the user — so nothing is dropped by the
   * choice, and `createQuery` therefore always passes `permissionMode: "auto"`
   * when the daemon stated nothing.
   */
  let permissionMode: conversationv1.AgentPermissionMode =
    fromVendorPermissionMode(DEFAULT_PERMISSION_MODE);
  let modelCatalog: conversationv1.ModelOption[] = [];
  /**
   * How many starts the liveness bound refused (see {@link liveSignalBoundMs}).
   * They are always in a row: a start that succeeds is this shim's last, since
   * one shim serves exactly one session.
   */
  let liveSignalMisses = 0;
  let started = false;
  /**
   * The start this shim process is running, while one is: every start waits
   * for it to settle before it runs its own ({@link startSession}).
   */
  const starting = new InFlight<StartSettlement>();
  /** The workspace's name, as StartSession stated it; unset until then. */
  let workspaceName: string | undefined;
  /**
   * The `SessionStarted` this session announced, kept for re-announcement.
   *
   * UNSET until StartSession succeeds, which is exactly when a watch has
   * nothing to be told.
   */
  let announcedStart: conversationv1.SessionStarted | undefined;
  /**
   * The death of the live query. A watch opened after the death -- a daemon
   * adopting this shim -- is told it again behind the re-announcement, so the
   * daemon learns the session cannot take a prompt from the session's own typed
   * fact, never from a fault's prose. It stands for the process's life: nothing
   * in this process restarts a query it lost (see onQueryLost), so the daemon
   * replaces the shim instead.
   */
  let standingDeath: conversationv1.SessionQueryDied | undefined;
  let standingDown = false;
  /** A model change accepted mid-turn, and the call still waiting on it. */
  const pendingModel = boundaryChange<conversationv1.AgentModel, shimv1.SetSessionModelResponse>();
  /**
   * An effort change accepted mid-turn, and the call still waiting on it. A
   * turn runs at ONE effort throughout, exactly as it runs on one model.
   */
  const pendingEffort = boundaryChange<conversationv1.AgentEffortLevel, shimv1.SetSessionEffortResponse>();
  let cadence: KeepaliveCadence | undefined;
  /**
   * How many keep-alive beats this session has sent, so each prompt is unique.
   *
   * Only ever increments — see {@link keepalivePromptText} for why two identical
   * keep-alive prompts are the pattern the numbering exists to break.
   */
  let keepaliveCount = 0;
  let startResolve: (() => void) | undefined;
  /**
   * Settles the same pending start as {@link startResolve}, with a named reason.
   *
   * TYPED TO A LABELED ERROR, so every settle site states whether asking again
   * can help: the label is decided where the failure was seen, never later.
   */
  let startReject: ((reason: VendorStartError) => void) | undefined;
  /** The pending start's own bound, cleared by whatever settles the start first. */
  let startTimer: ReturnType<typeof setTimeout> | undefined;
  /**
   * What the vendor DID emit before the pending start settled, kind by kind.
   *
   * Reset by every attempt, so a retry's record is its own and not the previous
   * attempt's. Bounded by {@link PRE_INIT_KINDS_KEPT}.
   */
  let preInitKinds: string[] = [];
  /** Whether {@link preInitKinds} dropped anything to its bound. */
  let preInitKindsDropped = 0;
  /**
   * The tail of the vendor child's stderr, for the child's WHOLE LIFE.
   *
   * Reset by each start ATTEMPT, so a retry's refusal quotes its own child and
   * not its predecessor's; never reset after that, so a death hours later
   * still quotes whatever the child last said. Bounded by
   * {@link VENDOR_STDERR_KEPT}.
   */
  let vendorStderrTail = "";
  /**
   * The rewind the last real prompt rode in on, until the vendor proves it took.
   *
   * A REWIND THAT IS REFUSED MUST NOT COST THE PROMPT. The refusal arrives
   * AFTER the prompt was queued -- as an error result, or as the child simply
   * exiting 1 -- so the prompt has to be held here to be delivered again on a
   * plain resume. Cleared the moment the rewound query answers.
   */
  let rewindWatch:
    | {
        readonly anchorUuid: string;
        readonly anchorTurnId: string;
        readonly said: conversationv1.UserSaid;
        /** True when the rewind was performed to precede a keep-alive, not a real prompt. */
        readonly keepalive: boolean;
        /** The send's client uuid, which a re-delivery must carry too: it is the same send. */
        readonly clientUuid: string;
        /** The peer declaration the send carried, which a re-delivery carries too. */
        readonly peer: PeerDeclaration | undefined;
      }
    | undefined;
  /**
   * How the vendor child ended, once it has.
   *
   * Read by {@link onQueryLost}, which is the one record a reader has for a
   * death. Absent means the child has not ended — or, for the mocked vendor,
   * that there was never a child to end.
   */
  let vendorExit: VendorEnd | undefined;
  let loop: Promise<void> | undefined;
  /**
   * WHERE THE LIVE QUERY'S MESSAGE LOOP IS PARKED: waiting on the vendor for
   * the next message, handling one, or held by the store writer's
   * backpressure. The teardown states it when the loop outlives its budget
   * after the close, so the overrun names what it was waiting on.
   */
  let loopPark: LoopPark | undefined;
  /**
   * What the cold gate's own compaction measured, kept for the phases AFTER it.
   *
   * `resuming` and `started` are pushed from `StartSession`, which is not where
   * the figures are read — the compaction is. Carrying them here is what lets
   * those two frames restate the same before/after pair the `summarized` frame
   * stated, rather than a second reading that could disagree with it. Absent
   * means no cold-gate compaction has landed in this process.
   */
  let coldCompactionFigures: CompactionFigures | undefined;
  /**
   * The vendor session the last SummarizeConversation `compact` on this shim
   * compacted, until the StartSession that resumes it takes it. A start
   * naming `compact` reads a compaction ALREADY MADE, so one with no match
   * here is a caller defect (shim.v1.StartSessionResume.cold_remediation).
   */
  let compactedForStart: string | undefined;
  /**
   * The summarizer model the last compaction's request named ("" for the
   * session's own), restated on the phases StartSession says after it.
   */
  let coldCompactionRequestedModel = "";
  /** Rows the store never acked by the time the teardown finished. */
  let lostRowsAtStandDown = 0;
  /** Every open `WatchAgent` tail, so the teardown can conclude each honestly. */
  const watchers = new Set<OpenWatcher>();
  /** Every open `WatchBash` stream, so the teardown can wait for its terminal. */
  const bashWatchers = new Set<OpenBashWatcher>();
  /**
   * Subagent ids the RECORD named at reconciliation.
   *
   * Two sources, both bounded by the conversation's own shape: the open
   * obligations the record named once at start, and every `created_agent_id`
   * this session has ANNOUNCED. The second is the load-bearing one — a
   * SYNCHRONOUS subagent runs inside the turn and is never a task, so the live
   * table never holds it, yet the daemon opens a WatchAgent on it the instant
   * it sees the spawn, before a single row of the child's exists.
   */
  const announcedAgents = new Set<string>();
  /**
   * The last write or edit this session folded, and which of the two it was.
   *
   * THE IDE-DIAGNOSTICS JOIN. The vendor's `diagnostics` attachment carries no
   * tool id at all, so `convert/attachments.ts` joins it to the change it
   * concerns by ADJACENCY -- and nothing ever assigned this, so every
   * diagnostics record fell to "IDE diagnostics arrived with no preceding write
   * or edit" and landed as residue instead of on the edit it belonged to.
   *
   * ONE remembered value, per the fold context's contract, and it is remembered
   * where every other cross-message observation is: from the entries the fold
   * produced. It carries the KIND as well as the id, because the report lands
   * on that unit's own arm -- a write's findings on `AgentWrite.diagnostics`,
   * an edit's on `AgentEdit.diagnostics` -- and nothing else in the diagnostics
   * record states which.
   */
  let lastChange: LastChange | undefined;
  /**
   * Cuts produced BEFORE the session had an identity to key them to.
   *
   * The cold gate's `compact` remediation runs inside `StartSession`, before
   * the identity is settled — a row cannot be written yet, and dropping it
   * would lose the one page line that makes the compaction visible in the feed
   * rather than only in the transcript. They are written the moment the
   * identity exists, in the order they happened, each with the boundary it
   * names (writeContextCut).
   */
  const pendingContextCuts: { cut: conversationv1.ContextCut; boundary: string | undefined }[] = [];

  // THE RECORD PLANE'S FAULTS ARE THE SESSION'S. `Persistence` raises a
  // store_unreachable fault and opens a degraded window when the store stops
  // answering, and nothing subscribing to them meant a store outage was visible
  // only in the shim's own log -- the daemon's diagnostics stayed healthy while
  // the conversation was being lost.
  deps.persistence.onFault((fault) => {
    pushes.fault(fault);
  });
  // A CLOSED WINDOW IS A RECOVERY, NOT A SECOND OUTAGE. The record plane
  // announces its window twice -- open when the store stops answering, closed
  // when it answers again -- and relaying both as fresh windows left the
  // session holding two windows for one outage AND a `store_unreachable` fault
  // that nothing ever lifted. The closed announcement resolves the component
  // instead: it closes the window already standing and clears the faults that
  // window explains.
  deps.persistence.onDegradedWindow((window) => {
    if (window.extent.case !== "closed") {
      pushes.recordDegradedWindow(window);
      return;
    }
    const dropped = Number(window.extent.value.droppedCount);
    if (!pushes.resolveComponent(window.component, dropped)) {
      pushes.recordDegradedWindow(window);
    }
  });
  // THE SHIM'S OWN LOG DYING IS A SESSION FACT. Once fd 3 is gone the shim has
  // no durable channel left to complain through, so WatchSession is the only
  // place the loss can still be stated -- and it is stated ONCE, as a fault and
  // a window that never closes, because nothing restores a lost record.
  (deps.onLogSinkPoisoned ?? onLogSinkPoisoned)((cause) => {
    pushes.fault(sessionFault({ kind: "logSinkPoisoned" }, LOG_SINK_COMPONENT, cause.message));
    pushes.openDegradedWindow(LOG_SINK_COMPONENT, `the durable log sink is poisoned: ${cause.message}`);
  });

  const gate = new PermissionGate({
    mainAgentId: () => requireIdentity().agentId,
    // The SAME set the daemon's own WatchAgent is answered from: an agent this
    // session announced is addressable, and nothing else is.
    agentFor: (vendorAgentId) => {
      const main = requireIdentity().agentId;
      if (vendorAgentId === main.value) return main;
      if (announcedAgents.has(vendorAgentId)) return subagentId(vendorAgentId);
      // THE LIVE REGISTRY IS THE OTHER ANNOUNCEMENT, AND IT IS KEYED THE WAY
      // THE VENDOR SPELLS THE ASK. `canUseTool`'s `agentID` is the agent TASK
      // id -- `task_started.task_id` for the `local_agent` task, verbatim
      // (testdata/captures/ctrl-b-detach-of-foreground-subagent: `agentID`
      // "a2c1930ea977473d4" is that task's id, and the subagent's own
      // transcript is `subagents/agent-a2c1930ea977473d4.jsonl`). What this
      // session ANNOUNCED under, however, is the spawning call's
      // `tool_use_id`, because that is the only agent identity the stream
      // plane carries (convert/fold-context.ts subagentBook). The two are
      // different strings for the same subagent, so an ask raised inside a
      // subagent resolved to nothing and landed on the main agent's book.
      //
      // `task_started` states BOTH ids in one message, which is exactly the
      // join the live table already holds -- so the task id is translated to
      // the announced book through it, never guessed.
      // FOREGROUND WORK INCLUDED: a synchronous subagent is a task the vendor
      // tracks too, and its asks name that task id exactly as a detached one's
      // do. `tracked` translates the id; it says nothing about liveness.
      //
      // THE FOLD'S PAIRING COMES FIRST, because the task's own call is NOT
      // always its spawn: a subagent RESUMED BY `SendMessage` runs a task whose
      // call is the send, and crediting its asks to the send's id addressed a
      // book nobody writes (2026-09-27). The fold names the agent from the join
      // its spawn recorded, or from the store's answer at the resume.
      const known = deps.fold.taskAgent(vendorAgentId);
      if (known.kind === "named") return known.agent;
      if (known.kind === "unknown") {
        const byTask = live.tracked(vendorAgentId);
        if (byTask?.toolUseId !== undefined && byTask.toolUseId !== "") {
          return subagentId(byTask.toolUseId);
        }
        // A vendor that names the spawning call directly is taken at its word.
        if (live.byToolUseId(vendorAgentId) !== undefined) return subagentId(vendorAgentId);
      }
      // NOTHING ON THE STREAM NAMES IT: a resume whose agent is unpaired here,
      // or an agent whose task this process never saw start (it restarted
      // since). The id is the vendor's task locator, and the store holds its
      // pairing. A miss is recorded there and the ask falls back to the main
      // agent, which is the contract for an unaddressable ask.
      return agentFromStore(vendorAgentId, "permission");
    },
    persist: (entries) => deps.persistence.write(entries),
    // THE RUNNING VENDOR TURN'S ATTRIBUTION, not the shim's open turn: a
    // question a task-notification turn asks while the keep-alive waits is a
    // real question, and hiding it would leave the vendor waiting forever. A
    // SUBAGENT's ask is the keep-alive's only when the keep-alive spawned it:
    // a backgrounded subagent keeps asking across the turns after its own.
    keepalive: (agentId) => askIsKeepalive(agentId),
    // THE SAME ATTRIBUTION NAMES THE ASK'S TURN: the open turn, unless the open
    // turn is the keep-alive and the keep-alive did not raise this ask.
    turn: (agentId) => turnFor(askIsKeepalive(agentId)),
    nowMs: deps.nowMs,
    onPermissionModeSet: (mode) => {
      permissionMode = mode;
      pushPermissionMode();
    },
    onAskOpened: () => {
      updateGaps.askOpened();
      withdrawJoinsForAsk();
    },
    unattended: () => open?.unattended === true,
    remoteControl: () => remoteControl.enabled,
  });

  /** Whether the ask raised on `agentId`'s book is the keep-alive's. */
  function askIsKeepalive(agentId: conversationv1.AgentId): boolean {
    return agentId.value === requireIdentity().agentId.value
      ? keepaliveScope.producing()
      : keepaliveScope.spawned(agentId.value);
  }

  /**
   * THE TURN A ROW PRODUCED NOW BELONGS TO, under its keep-alive attribution:
   * the open turn, except that while the keep-alive is the open turn only the
   * keep-alive's own rows carry its id, and a row it did not produce belongs
   * to the vendor turn adopted beside it. With no turn open, a row belongs to
   * the turn a kill just stopped while that turn's stop result is still owed,
   * and otherwise to no turn -- which a vendor turn's own frames never meet,
   * because {@link adoptVendorTurn} opens one for them first.
   */
  function turnFor(
    keepalive: boolean,
    running: VendorTurn = sends.current(),
  ): conversationv1.TurnId | undefined {
    if (keepalive) return open?.keepalive === true ? open.id : undefined;
    switch (running.kind) {
      case "send":
        // THE SEND THE VENDOR ECHOED. The keep-alive's own frames were taken
        // above; a frame inside the keep-alive's vendor turn that the keep-alive
        // did not produce (a backgrounded subagent's) is charged as a frame
        // outside any stamped turn.
        if (running.send.keepalive) return unstatedTurn();
        return open?.id.value === running.send.turnId
          ? open.id
          : create(conversationv1.TurnIdSchema, { value: running.send.turnId });
      case "vendor":
        // THE STOPPED TURN'S TAIL, when the vendor turn is no adopted one: a
        // kill clears the slot before the vendor's stop result arrives
        // (engine/turn.ts), and a stop result that names no send is the
        // stopped turn's own terminal (adoptVendorTurn declines to adopt it).
        return adopted?.id ?? stopCommand?.turn;
      case "unknown":
        // NEVER A GUESS: the echo named no send of ours (recorded at ERROR by
        // the ledger), so the frame belongs to no turn of ours.
        return undefined;
      case "unstated":
        return unstatedTurn();
    }
  }

  /**
   * The turn a frame OUTSIDE ANY STAMPED VENDOR TURN is charged to: a vendor
   * turn's preamble (init, a UserPromptSubmit hook, a status line) and detached
   * work arriving between turns carry no echo, so no id speaks to them. They
   * stay with the real turn in the send slot, else the adopted turn, else a
   * stopped turn still owed its stop result. This is not a reply's
   * attribution: every reply is attributed by its echo above.
   */
  function unstatedTurn(): conversationv1.TurnId | undefined {
    if (open !== undefined && !open.keepalive) return open.id;
    if (adopted !== undefined) return adopted.id;
    return stopCommand?.turn;
  }

  /**
   * The workspace's name StartSession stated. A query is only ever created
   * after StartSession has recorded it, so its absence is a defect.
   */
  function requireWorkspaceName(): string {
    if (workspaceName === undefined) {
      throw new Error("shim session: a query was created before StartSession named the workspace");
    }
    return workspaceName;
  }

  function requireIdentity(): SessionIdentity {
    if (identity === undefined) {
      throw new Error("shim session: the main agent identity is not established yet");
    }
    return identity;
  }

  /**
   * What the fold holds for one message, under that message's attribution.
   *
   * THE KEEP-ALIVE'S TURN ID NAMES ONLY ITS OWN ROWS. A message the keep-alive
   * did not produce is folded with no turn while the keep-alive is the open
   * turn — otherwise a vendor turn nobody asked for would write served rows
   * keyed to a turn id that must never reach the wire.
   */
  function foldContext(attribution: KeepaliveAttribution, running?: VendorTurn): FoldContext {
    const turn = turnFor(attribution.keepalive, running);
    return {
      mainAgentId: requireIdentity().agentId,
      ...(turn === undefined ? {} : { turnId: turn }),
      keepalive: attribution.keepalive,
      nowMs: deps.nowMs,
      // DIAGNOSTIC-ONLY session facts the terminal's api-failure record reads.
      // The config-dir is the ACCOUNT the failing token belonged to (a path,
      // never a credential), and the model is what the turn ran under; neither
      // crosses the wire.
      claudeConfigDir: deps.env.configDir,
      ...(effectiveModel === "" ? {} : { model: effectiveModel }),
      ...(lastChange === undefined ? {} : { lastChange }),
      // THE KEEP-ALIVE IS NOBODY'S STOP: only a main-thread message reads it.
      ...(attribution.keepalive || stopCommand?.command === undefined ? {} : { stopCommand: stopCommand.command }),
      ...(attribution.keepalive || failedCompactionError === undefined
        ? {}
        : { compactionFailure: { error: failedCompactionError, stopped: stopCommand !== undefined } }),
      pendingAsk: (toolUseId) => gate.pendingAsk(toolUseId),
      deniedCall: (toolUseId) => gate.deniedCall(toolUseId),
      reportFault: (_kind, detail) => {
        noteConverterDefect(detail);
      },
      liveTask: (taskId) => {
        // LIVE OR FOREGROUND: a task frame of work that has not moved yet — the
        // patch that moves it among them — still needs its spawning call.
        const entry = live.tracked(taskId);
        if (entry === undefined) return undefined;
        // THE KIND TRAVELS WITH IT: the vendor's live level states a task's
        // `task_type` even for a task whose start this process never saw.
        return {
          toolUseId: entry.toolUseId ?? "",
          ...(entry.taskType === undefined ? {} : { taskType: entry.taskType }),
        };
      },
    };
  }

  // -- the converter's own health -------------------------------------------

  /** Which component a converter defect is reported against, on both sides. */
  const CONVERTER_COMPONENT = "converter";

  /** Open while the converter is refusing messages; counts what it refused. */
  let converterDegraded: { droppedCount: number } | undefined;
  /** Set by the fault channel during ONE fold call, cleared before the next. */
  let converterDefectThisMessage = false;
  /** Set by any refusal within the turn now open; cleared when that turn ends. */
  let converterDefectThisTurn = false;

  /**
   * The fold refused a vendor message.
   *
   * The fault is standing (the session is unhealthy) and the window is OPEN
   * until a message converts cleanly. Every refusal counts toward the window's
   * `dropped_count`, which is the only place the number of lost records is
   * ever stated.
   */
  function noteConverterDefect(detail: string): void {
    converterDefectThisMessage = true;
    converterDefectThisTurn = true;
    if (converterDegraded === undefined) {
      converterDegraded = { droppedCount: 0 };
      pushes.openDegradedWindow(
        CONVERTER_COMPONENT,
        "the fold refused a vendor message it should have modelled",
      );
    }
    converterDegraded.droppedCount += 1;
    LOGGER.error(
      { component: CONVERTER_COMPONENT, detail, dropped_count: converterDegraded.droppedCount },
      "the converter refused a vendor message; the session is degraded until one converts",
    );
    pushes.fault(sessionFault({ kind: "converterDefect" }, CONVERTER_COMPONENT, detail));
  }

  /** A TURN converted with nothing refused: the converter is well. */
  function noteConverterHealthy(): void {
    if (converterDegraded === undefined) return;
    const droppedCount = converterDegraded.droppedCount;
    converterDegraded = undefined;
    pushes.resolveComponent(CONVERTER_COMPONENT, droppedCount);
  }

  // -- session-level pushes the shim itself produces ------------------------

  /** The transcript scan behind `pushSessionTitle`, minted on first use. */
  let titleTail: TranscriptTitleTail | undefined;

  /** Arms this engine states itself; a fold-produced duplicate is dropped. */
  const OWNED_ARMS = new Set([
    "diagnostics",
    "contextUsage",
    "mcpServer",
    "modelChanged",
    "permissionModeChanged",
    "identityRotated",
    "queryDied",
    "compacting",
    "fastMode",
    "title",
  ]);

  function pushModel(): void {
    pushes.push(
      create(conversationv1.SessionUpdateSchema, {
        update: {
          case: "modelChanged",
          value: create(conversationv1.SessionModelChangedSchema, {
            effectiveModel: create(conversationv1.AgentModelSchema, { name: effectiveModel }),
          }),
        },
      }),
    );
  }

  /**
   * THE MODEL THE VENDOR SAYS IT ANSWERED ON.
   *
   * The vendor can serve a model nobody asked for — a refusal fallback retries
   * on another model and says so ONLY through the next assistant message's
   * `message.model`. The chip a surface draws is the model in effect, not the
   * last `SetSessionModel`, so the reported name is adopted as truth and pushed
   * whenever it differs.
   *
   * A `<synthetic>` MARKER IS NEVER A MODEL: it is the CLI's stand-in for "no
   * real nameable model", and adopting it would put an unspawnable id in the
   * picker and in every later authoritative field.
   */
  function noteReportedModel(reported: unknown): void {
    if (typeof reported !== "string") return;
    const name = reported.trim();
    if (name === "") return;
    if (name === SYNTHETIC_MODEL) {
      LOGGER.debug(
        { reported: name },
        "the vendor reported the synthetic marker as its model; it is not a model and is not adopted",
      );
      return;
    }
    if (name === effectiveModel) return;
    LOGGER.debug(
      { previous_model: effectiveModel, effective_model: name },
      "the vendor answered on a model the shim did not ask for; adopting it as the effective model",
    );
    effectiveModel = name;
    pushModel();
  }

  /**
   * FAST MODE, from the two places the vendor states it.
   *
   * `init` states it at the session's start (and again after every rotation),
   * and EVERY `result` restates it — which is what makes a mid-session change
   * observable at all, since the vendor announces nothing when it flips. ONE
   * PRODUCER: the fold's own `fast_mode` row still lands in the record, but the
   * push is the engine's, so no consumer ever sees the same flip twice.
   *
   * Unchanged values are dropped by the fan-out itself, and a joining consumer
   * is replayed the current one.
   */
  function noteFastMode(state: unknown, reason: unknown): void {
    if (typeof state !== "string" || state === "") return;
    LOGGER.logVerbose({ fast_mode_state: state }, "the vendor stated its fast-mode state");
    pushes.push(fastModeUpdate(state, typeof reason === "string" ? reason : undefined));
  }

  /**
   * THE PERMISSION MODE THE VENDOR SAYS IS IN FORCE.
   *
   * `init` states it, and since the start no longer waits for `init` that
   * statement lands with the FIRST TURN — after the opening already announced
   * the mode the start asked for. So it is adopted and pushed exactly like a
   * `SetSessionPermissionMode` would be when the two disagree, and does nothing
   * at all when they agree, which is the ordinary case.
   */
  function notePermissionMode(reported: conversationv1.AgentPermissionMode): void {
    if (reported.mode.case === permissionMode.mode.case) return;
    LOGGER.debug(
      { previous_permission_mode: permissionMode.mode.case ?? "", permission_mode: reported.mode.case ?? "" },
      "the vendor reported a permission mode the shim did not ask for; adopting it",
    );
    permissionMode = reported;
    pushPermissionMode();
  }

  function pushPermissionMode(): void {
    pushes.push(
      create(conversationv1.SessionUpdateSchema, {
        update: {
          case: "permissionModeChanged",
          value: create(conversationv1.SessionPermissionModeChangedSchema, { permissionMode }),
        },
      }),
    );
  }

  /**
   * A vendor number as an int64 field.
   *
   * The vendor reports some of these as FRACTIONS (`percentage` arrives as
   * 0.85), and `BigInt()` throws outright on a non-integer — which would turn
   * one fractional field into a lost context-usage push and a spurious fault.
   * A fraction is rounded and RECORDED, so a token count that should never have
   * been fractional is visible rather than quietly absorbed.
   */
  function asInt64(value: number, field: string): bigint {
    if (Number.isInteger(value)) return BigInt(value);
    LOGGER.debug(
      { field, value },
      "the vendor reported a fractional value for an integer field; rounding it",
    );
    return BigInt(Math.round(value));
  }

  /**
   * Context usage, mapped field by field from the vendor's own answer.
   *
   * NEVER DERIVED FROM USAGE FRAMES: the vendor knows what its context holds
   * and a sum of per-request usage does not. `gridRows` is dropped on purpose —
   * it is a rendering of the categories, and shipping a second representation
   * of the same numbers invites the two to disagree.
   */
  function contextUsageUpdate(usage: ContextUsageLike): conversationv1.SessionUpdate {
    return create(conversationv1.SessionUpdateSchema, {
      update: {
        case: "contextUsage",
        value: create(conversationv1.SessionContextUsageSchema, {
          totalTokens: asInt64(usage.totalTokens, "usage.totalTokens"),
          maxTokens: asInt64(usage.maxTokens, "usage.maxTokens"),
          rawMaxTokens: asInt64(usage.rawMaxTokens, "usage.rawMaxTokens"),
          percentage: asInt64(usage.percentage, "usage.percentage"),
          model: usage.model,
          isAutoCompactEnabled: usage.isAutoCompactEnabled,
          categories: usage.categories.map((category) =>
            create(conversationv1.SessionContextCategorySchema, {
              label: category.name,
              tokens: asInt64(category.tokens, "category.tokens"),
              color: category.color,
              ...(category.isDeferred === undefined ? {} : { isDeferred: category.isDeferred }),
            }),
          ),
          memoryFiles: usage.memoryFiles.map((file) =>
            create(conversationv1.SessionContextMemoryFileSchema, {
              path: file.path,
              type: file.type,
              tokens: asInt64(file.tokens, "file.tokens"),
            }),
          ),
          mcpTools: usage.mcpTools.map((tool) =>
            create(conversationv1.SessionContextMcpToolSchema, {
              name: tool.name,
              serverName: tool.serverName,
              tokens: asInt64(tool.tokens, "tool.tokens"),
              ...(tool.isLoaded === undefined ? {} : { isLoaded: tool.isLoaded }),
            }),
          ),
          deferredBuiltinTools: (usage.deferredBuiltinTools ?? []).map((tool) =>
            create(conversationv1.SessionContextDeferredBuiltinToolSchema, {
              name: tool.name,
              tokens: asInt64(tool.tokens, "tool.tokens"),
              isLoaded: tool.isLoaded,
            }),
          ),
          systemTools: (usage.systemTools ?? []).map((tool) =>
            create(conversationv1.SessionContextSystemToolSchema, {
              name: tool.name,
              tokens: asInt64(tool.tokens, "tool.tokens"),
            }),
          ),
          systemPromptSections: (usage.systemPromptSections ?? []).map((section) =>
            create(conversationv1.SessionContextSystemPromptSectionSchema, {
              name: section.name,
              tokens: asInt64(section.tokens, "section.tokens"),
            }),
          ),
          agents: usage.agents.map((agent) =>
            create(conversationv1.SessionContextAgentSchema, {
              agentType: agent.agentType,
              source: agent.source,
              tokens: asInt64(agent.tokens, "agent.tokens"),
            }),
          ),
          ...(usage.slashCommands === undefined
            ? {}
            : {
                slashCommands: create(conversationv1.SessionContextSlashCommandsSchema, {
                  totalCommands: asInt64(usage.slashCommands.totalCommands, "usage.slashCommands.totalCommands"),
                  includedCommands: asInt64(usage.slashCommands.includedCommands, "usage.slashCommands.includedCommands"),
                  tokens: asInt64(usage.slashCommands.tokens, "usage.slashCommands.tokens"),
                }),
              }),
          ...(usage.skills === undefined
            ? {}
            : {
                skills: create(conversationv1.SessionContextSkillsSchema, {
                  totalSkills: asInt64(usage.skills.totalSkills, "usage.skills.totalSkills"),
                  includedSkills: asInt64(usage.skills.includedSkills, "usage.skills.includedSkills"),
                  tokens: asInt64(usage.skills.tokens, "usage.skills.tokens"),
                  skillFrontmatter: usage.skills.skillFrontmatter.map((skill) =>
                    create(conversationv1.SessionContextSkillFrontmatterSchema, {
                      name: skill.name,
                      source: skill.source,
                      tokens: asInt64(skill.tokens, "skill.tokens"),
                    }),
                  ),
                }),
              }),
          ...(usage.autoCompactThreshold === undefined
            ? {}
            : { autoCompactThreshold: asInt64(usage.autoCompactThreshold, "usage.autoCompactThreshold") }),
          ...(usage.messageBreakdown === undefined
            ? {}
            : {
                messageBreakdown: create(conversationv1.SessionContextMessageBreakdownSchema, {
                  toolCallTokens: asInt64(usage.messageBreakdown.toolCallTokens, "usage.messageBreakdown.toolCallTokens"),
                  toolResultTokens: asInt64(usage.messageBreakdown.toolResultTokens, "usage.messageBreakdown.toolResultTokens"),
                  attachmentTokens: asInt64(usage.messageBreakdown.attachmentTokens, "usage.messageBreakdown.attachmentTokens"),
                  assistantMessageTokens: asInt64(usage.messageBreakdown.assistantMessageTokens, "usage.messageBreakdown.assistantMessageTokens"),
                  userMessageTokens: asInt64(usage.messageBreakdown.userMessageTokens, "usage.messageBreakdown.userMessageTokens"),
                  redirectedContextTokens: asInt64(usage.messageBreakdown.redirectedContextTokens, "usage.messageBreakdown.redirectedContextTokens"),
                  unattributedTokens: asInt64(usage.messageBreakdown.unattributedTokens, "usage.messageBreakdown.unattributedTokens"),
                  toolCallsByType: usage.messageBreakdown.toolCallsByType.map((entry) =>
                    create(conversationv1.SessionContextToolCallsByTypeSchema, {
                      name: entry.name,
                      callTokens: asInt64(entry.callTokens, "entry.callTokens"),
                      resultTokens: asInt64(entry.resultTokens, "entry.resultTokens"),
                    }),
                  ),
                  attachmentsByType: usage.messageBreakdown.attachmentsByType.map((entry) =>
                    create(conversationv1.SessionContextAttachmentsByTypeSchema, {
                      name: entry.name,
                      tokens: asInt64(entry.tokens, "entry.tokens"),
                    }),
                  ),
                }),
              }),
          ...(usage.apiUsage === null
            ? {}
            : {
                apiUsage: create(conversationv1.SessionContextApiUsageSchema, {
                  inputTokens: asInt64(usage.apiUsage.input_tokens, "usage.apiUsage.input_tokens"),
                  outputTokens: asInt64(usage.apiUsage.output_tokens, "usage.apiUsage.output_tokens"),
                  cacheCreationInputTokens: asInt64(usage.apiUsage.cache_creation_input_tokens, "usage.apiUsage.cache_creation_input_tokens"),
                  cacheReadInputTokens: asInt64(usage.apiUsage.cache_read_input_tokens, "usage.apiUsage.cache_read_input_tokens"),
                }),
              }),
        }),
      },
    });
  }

  /**
   * WHERE A COLD-GATE COMPACTION HAS GOT TO.
   *
   * The compaction the cold gate performs runs INSIDE `StartSession`, so it has
   * no turn to narrate through and no frame of its own: without this arm a user
   * who answered the gate with "compact and resume" watches a minute of nothing
   * anywhere. Each phase is one frame, and a consumer draws the last one stated.
   *
   * THE FIGURES ARE ONLY EVER STATED WHERE THE COMPACTION KNOWS THEM. `0` is
   * what the proto documents as "not known yet" and is never an estimate: the
   * before figure is the transcript's own, as the gate read it, and the after
   * figure is the summary's output tokens, which is what remains in context.
   * The spend is the summarizing query's own account of what it cost, so it
   * is stated only once that query has answered.
   */
  function compactionProgressUpdate(
    phase: conversationv1.SessionCompactionPhase,
    figures: Partial<CompactionFigures> & { error?: string } = {},
  ): conversationv1.SessionUpdate {
    const spend = figures.spend;
    return create(conversationv1.SessionUpdateSchema, {
      update: {
        case: "compactionProgress",
        value: create(conversationv1.SessionCompactionProgressSchema, {
          phase,
          tokensBefore: asInt64(figures.tokensBefore ?? 0, "compaction.tokensBefore"),
          tokensAfter: asInt64(figures.tokensAfter ?? 0, "compaction.tokensAfter"),
          ...(figures.error === undefined ? {} : { error: figures.error }),
          ...(spend === undefined
            ? {}
            : {
                spend: create(conversationv1.SessionCompactionSpendSchema, {
                  model: create(conversationv1.AgentModelSchema, { name: spend.model }),
                  tokens: asInt64(spend.tokens, "compaction.spend.tokens"),
                }),
              }),
        }),
      },
    });
  }

  /**
   * One cold-gate compaction phase, said to the fan-out and to the log at once.
   *
   * The two phases `StartSession` itself owns — `resuming` and `started` —
   * restate the figures {@link coldCompactionFigures} kept from the compaction
   * rather than reading the transcript again, so the whole sequence carries one
   * pair of numbers.
   */
  function pushColdCompactionPhase(
    which: conversationv1.SessionCompactionPhase,
    said: LogMessage,
  ): void {
    narrateCompactionPhase(which, coldCompactionFigures ?? {}, said, coldCompactionRequestedModel);
  }

  /**
   * One compaction phase, said to the fan-out and to the log at once, with the
   * same fields wherever it is said from. CONTEXT is what only the caller
   * knows (the vendor session the compaction runs on).
   */
  function narrateCompactionPhase(
    which: conversationv1.SessionCompactionPhase,
    figures: Partial<CompactionFigures> & { error?: string },
    said: LogMessage,
    requestedModel: string,
    context: Record<string, string> = {},
  ): void {
    pushes.push(compactionProgressUpdate(which, figures));
    LOGGER.info({
        ...context,
        phase: conversationv1.SessionCompactionPhase[which],
        // THE MODEL THE REQUEST NAMED, on every phase: `summarizer_model` is
        // the model that answered, so it is unknown until the summary is in.
        requested_model: requestedModel,
        tokens_before: figures.tokensBefore ?? 0,
        tokens_after: figures.tokensAfter ?? 0,
        summarizer_model: figures.spend?.model ?? "",
        summarizer_tokens: figures.spend?.tokens ?? 0,
        ...(figures.error === undefined ? {} : { cause: figures.error }),
      },
      said,
    );
  }

  /**
   * THE VENDOR'S OWN SUMMARY OF THIS CONVERSATION, when it has stated one.
   *
   * It is written to the transcript and NOWHERE ELSE — no SDK message
   * announces it — so the shim reads it, incrementally, at the same two edges
   * it reports the context usage at: the session's start and the end of every
   * turn. Nothing is pushed until the vendor states a title, and nothing is
   * pushed again until it states a DIFFERENT one; the tail is what decides
   * both (engine/title.ts).
   *
   * THE TAIL IS PER TRANSCRIPT. A clear rotates the conversation to a new
   * vendor session id and therefore to a new file, so a tail whose file is no
   * longer the current one is replaced rather than read at a stale offset.
   */
  function pushSessionTitle(): void {
    const current = identity;
    if (current === undefined) return;
    const file = transcriptPath(deps.env.configDir, deps.env.cwd, current.vendorSessionId);
    if (titleTail === undefined || titleTail.file !== file) {
      titleTail = new TranscriptTitleTail(file);
    }
    const title = titleTail.read();
    if (title === undefined) return;
    pushes.push(sessionTitleUpdate(title));
  }

  /**
   * WHERE A FORK OF THIS CONVERSATION WOULD END, asked of the PARENT's shim
   * under the parent's delivery lock (endpoint_get_fork_point.proto).
   *
   * A shim with no session has nothing in flight, so the whole transcript is
   * the fork; otherwise the tracker names the final record of the newest turn
   * this process concluded, or the opener of the turn in flight when it has
   * concluded none. A keep-alive is never a turn of the conversation, so it is
   * neither open nor uninherited here.
   */
  function getForkPoint(): shimv1.GetForkPointResponse {
    const now = deps.nowMs();
    const current = identity;
    if (current === undefined) {
      LOGGER.info({ through_ms: now }, "named the fork point: no session, the whole transcript");
      return forkPointAnswered({ kind: "whole", throughMs: now, uninherited: [] });
    }
    const openTurns: OpenForkTurn[] = [];
    for (const turn of [open, adopted]) {
      if (turn === undefined || turn.keepalive) continue;
      const turnId = turn.id.value;
      openTurns.push({
        turnId,
        startedAtMs: turn.startedAtMs,
        openerUuid: forkPoints.firstRecord(turnId) ?? (turn.adopted === true ? undefined : promptUuid(turnId)),
      });
    }
    const answer = nothingFinishedBefore(forkPoints.point(openTurns, now), current.vendorSessionId);
    if (answer.kind === "unresolved") {
      LOGGER.error({ open_turns: openTurns.map((turn) => turn.turnId), cause: answer.detail }, "no fork point could be named");
    } else if (answer.kind === "nothing_finished") {
      // A caller's request, not a fault: the daemon refuses the create up front.
      LOGGER.info({ open_turns: openTurns.map((turn) => turn.turnId), cause: answer.detail }, "named no fork point: the turn in flight is the conversation's first");
    } else {
      LOGGER.info(
        {
          extent: answer.kind,
          record: answer.kind === "whole" ? "" : answer.recordUuid,
          through_ms: answer.throughMs,
          uninherited_turns: answer.uninherited,
        },
        "named the fork point",
      );
    }
    return forkPointAnswered(answer);
  }

  /**
   * A point before the opener of the turn in flight carries nothing when that
   * opener is the transcript's first record: the turn is the conversation's
   * first. Answered as `nothing_finished` here, so the create that asked is
   * refused before anything is made for it, rather than by the child's
   * ForkSession after its worktree exists.
   */
  function nothingFinishedBefore(answer: ForkPointAnswer, vendorSessionId: string): ForkPointAnswer {
    if (answer.kind !== "before_record") return answer;
    const file = transcriptPath(deps.env.configDir, deps.env.cwd, vendorSessionId);
    if (!existsSync(file)) return answer;
    if (openerPlace(forkableRecords(file), answer.recordUuid).kind !== "first") return answer;
    return { kind: "nothing_finished", detail: openerIsFirstDetail(answer.recordUuid) };
  }

  /**
   * Revise one settled response on an ephemeral fork of the conversation
   * (shim.v1.ReviseResponse). The fork ends where GetForkPoint says a fork
   * taken now would, so a turn in flight is never part of it, and it takes no
   * tools: the answer is prose about the conversation, never work in it.
   */
  function reviseSettledResponse(
    request: shimv1.ReviseResponseRequest,
    signal?: AbortSignal,
  ): Promise<shimv1.ReviseResponseResponse> {
    return reviseResponse(
      {
        spend: measurements.vendorSpend,
        vendorSessionId: () => (started && identity !== undefined ? identity.vendorSessionId : undefined),
        cut: revisionCut,
        build: ({ parentSessionId, upTo }, prompt, abortController) =>
          openQuery({
            profile: sessionProfile(),
            binding: { kind: "ephemeral_fork", parentSessionId },
            workspaceName: requireWorkspaceName(),
            ...(upTo === undefined ? {} : { resumeSessionAt: upTo }),
            permissionMode: "plan",
            canUseTool: () => Promise.resolve(denyResult("a response revision takes no tools")),
            abortController,
            prompt,
            ...(effectiveModel === "" ? {} : { model: effectiveModel }),
          }),
        writeRevision: writeResponseRevision,
        nowMs: deps.nowMs,
      },
      request,
      signal,
    );
  }

  /**
   * Where a revision's fork ends: the record a fork taken now would end on,
   * resolved in the session's transcript, or the live end of a conversation
   * with no concluded turn to name (rolled-back turns excluded).
   */
  function revisionCut(vendorSessionId: string): RevisionCut {
    const answered = getForkPoint();
    if (answered.result.case !== "success") {
      return { kind: "unresolved", detail: answered.result.value?.detail ?? "GetForkPoint answered no arm" };
    }
    const point = answered.result.value.point;
    if (point === undefined) throw new Error("shim session: GetForkPoint answered success without a point");
    if (point.extent.case === "whole") return { kind: "cut", upTo: resumeAtLiveEnd(vendorSessionId).resumeSessionAt };
    const resolved = resolveUpTo(forkableRecords(transcriptPath(deps.env.configDir, deps.env.cwd, vendorSessionId)), point);
    return resolved.kind === "ok" ? { kind: "cut", upTo: resolved.upTo } : { kind: "unresolved", detail: resolved.detail };
  }

  /**
   * MAKE THIS SHIM'S CONVERSATION A FORK, before any session starts
   * (endpoint_fork_session.proto). The daemon persists the answered id and
   * resumes it with StartSession, so a fork is made once whatever the start
   * that follows does.
   */
  async function forkSession(request: shimv1.ForkSessionRequest): Promise<shimv1.ForkSessionResponse> {
    if (started) {
      const detail = "this shim already started its session; a fork is made only before one starts";
      LOGGER.error({ parent_vendor_session_id: request.parentVendorSessionId, detail }, "a fork was asked of a shim whose session already started");
      return forkSessionRefused("already_started", detail);
    }
    if (request.point === undefined) {
      // The validator refuses an unset point before the engine is reached.
      throw new Error("shim session: ForkSession reached the engine with no point");
    }
    return forkSessionAnswered(
      await forkVendorConversation(
        {
          configDir: deps.env.configDir,
          stateDir: deps.env.stateDir,
          cwd: deps.env.cwd,
          forkVendorSession: deps.forkVendorSession,
        },
        {
          parentVendorSessionId: request.parentVendorSessionId,
          parentWorkspaceDir: request.parentWorkspaceDir,
          parentAccountRoot: request.parentAccountRoot,
          point: request.point,
        },
      ),
    );
  }

  /**
   * WHICH AGENT of a session one vendor task id names, from the store's locator
   * pairing, with the name its spawn gave it. An unpaired task id is an answer
   * (its agent is not on record yet); only a store that could not answer is a
   * failure, recorded here, at the read that owns it.
   */
  async function resolveVendorTaskHere(
    request: shimv1.ResolveVendorTaskRequest,
  ): Promise<shimv1.ResolveVendorTaskResponse> {
    const session = request.session ?? create(conversationv1.AgentIdSchema, {});
    const answer = await deps.persistence.agentByVendorTask(session, request.vendorTaskId);
    switch (answer.kind) {
      case "found": {
        const requestedName = answer.commission?.requestedName;
        LOGGER.debug(
          { task_id: request.vendorTaskId, agent: answer.agent.value, named: requestedName !== undefined },
          "a vendor task id was resolved to its agent",
        );
        return create(shimv1.ResolveVendorTaskResponseSchema, {
          result: {
            case: "success",
            value: create(shimv1.ResolveVendorTaskSuccessSchema, {
              agent: {
                case: "found",
                value: create(shimv1.ResolveVendorTaskAgentSchema, {
                  agent: answer.agent,
                  ...(requestedName === undefined || requestedName === "" ? {} : { requestedName }),
                }),
              },
            }),
          },
        });
      }
      case "not_found":
        LOGGER.debug({ task_id: request.vendorTaskId }, "no agent of the session is paired with the vendor task id");
        return create(shimv1.ResolveVendorTaskResponseSchema, {
          result: {
            case: "success",
            value: create(shimv1.ResolveVendorTaskSuccessSchema, {
              agent: { case: "notRecorded", value: create(shimv1.ResolveVendorTaskNotRecordedSchema, {}) },
            }),
          },
        });
      case "failed":
        LOGGER.error(
          { task_id: request.vendorTaskId, detail: answer.detail },
          "the store could not say which agent a vendor task id names",
        );
        return create(shimv1.ResolveVendorTaskResponseSchema, {
          result: {
            case: "failure",
            value: create(shimv1.ResolveVendorTaskFailureSchema, {
              detail: answer.detail,
              kind: { case: "storeUnavailable", value: create(shimv1.ResolveVendorTaskStoreUnavailableSchema, {}) },
            }),
          },
        });
    }
  }

  /**
   * WHICH SESSIONS hold the two ends of one cross-session delivery, from the
   * host's store. An end no recorded session holds is an answer (an outside
   * session, or a record not written yet); only a store that could not answer
   * is a failure, recorded here, at the read that owns it.
   */
  async function resolvePeerDeliveryHere(
    request: shimv1.ResolvePeerDeliveryRequest,
  ): Promise<shimv1.ResolvePeerDeliveryResponse> {
    const deliveryId = request.deliveryId?.value ?? "";
    const answer = await deps.persistence.peerDelivery(deliveryId);
    if (answer.kind === "failed") {
      LOGGER.error(
        { delivery_id: deliveryId, detail: answer.detail },
        "the store could not say which sessions hold a peer delivery",
      );
      return create(shimv1.ResolvePeerDeliveryResponseSchema, {
        result: {
          case: "failure",
          value: create(shimv1.ResolvePeerDeliveryFailureSchema, {
            detail: answer.detail,
            kind: { case: "storeUnavailable", value: create(shimv1.ResolvePeerDeliveryStoreUnavailableSchema, {}) },
          }),
        },
      });
    }
    LOGGER.debug(
      { delivery_id: deliveryId, sender: answer.sender?.value ?? "not recorded", recipient: answer.recipient?.value ?? "not recorded" },
      "a peer delivery was resolved to its ends",
    );
    return create(shimv1.ResolvePeerDeliveryResponseSchema, {
      result: {
        case: "success",
        value: create(shimv1.ResolvePeerDeliverySuccessSchema, {
          sender: deliveryEndOf(answer.sender),
          recipient: deliveryEndOf(answer.recipient),
        }),
      },
    });
  }

  /**
   * Every conversation filed under this shim's working directory.
   *
   * IT ANSWERS THE DIRECTORY, NOT THE SESSION, so a shim with no identity yet
   * still answers: the list is a fact about the working directory, and a
   * session that has not named itself simply flags nothing as bound.
   */
  function readTranscriptsHere(): shimv1.ReadTranscriptsResponse {
    const read = readTranscripts(
      deps.env.configDir,
      deps.env.cwd,
      identity?.vendorSessionId,
      deps.nowMs(),
    );
    return read.kind === "ok" ? transcriptsRead(read.transcripts) : transcriptsRefused(read);
  }

  /**
   * THE CONTEXT READINGS ARE SERIAL (engine/serial-probe.ts), so a turn-end
   * probe can never be overtaken by a slower mid-turn one and leave a stale
   * figure standing on the topbar's chip and the footer's cell.
   */
  const contextProbe = new SerialProbe(() => probeContextUsage());

  function pushContextUsage(): Promise<void> {
    return contextProbe.run();
  }

  /**
   * REFRESH THE CONTEXT READING AFTER A MAIN-AGENT API RESPONSE. The topbar's
   * chip states the context held and the footer's cell how much the turn has
   * grown it, both from this one reading, so both move while the turn runs
   * rather than only at its end. Only the MAIN agent's responses count: a
   * subagent's never enters the main window. A keep-alive's does not either,
   * because its exchange is rewound away. Refreshes COALESCE: while one is
   * queued and not yet started, another response asks for nothing more, since
   * the queued probe will read the later state anyway.
   */
  function noteMainApiResponse(message: SdkMessage, attribution: KeepaliveAttribution, running: VendorTurn): void {
    if (message.type !== "assistant") return;
    if (spawningCallOfMessage(message) !== undefined) return;
    if ((message.message as { usage?: unknown } | undefined)?.usage === undefined) return;
    if (attribution.keepalive) return;
    // THE TURN THE RESPONSE BELONGS TO, BY ITS ECHO: a vendor-started turn's
    // response moves the window as much as a StartTurn's does.
    const turn = turnFor(false, running);
    if (turn === undefined) return;
    if (contextProbe.refreshPending) {
      LOGGER.logVerbose({}, "a context refresh is already queued; this response rides it");
      return;
    }
    const turnId = turn.value;
    LOGGER.debug({ turn_id: turnId }, "a main-agent API response landed; refreshing the context reading");
    void contextProbe.refresh().catch((err: unknown) => {
      LOGGER.error(
        { turn_id: turnId, cause: err instanceof Error ? err.message : String(err) },
        "the mid-turn context refresh failed before it could push a reading",
      );
    });
  }

  /**
   * COUNT THE VENDOR CALL A MESSAGE CARRIES (engine/vendor-spend.ts), BEFORE
   * any frame it causes is pushed: the watch states the counted spend ahead of
   * the next frame it carries (shim.v1.ShimMeasurements vendor_spend). A
   * subagent's call is spent under the cause of the turn that spawned it, and
   * a spawn this message makes is noted under its own call's cause.
   */
  function noteVendorCall(message: SdkMessage, attribution: KeepaliveAttribution, running: VendorTurn): void {
    const ledger = measurements.vendorSpend;
    if (message.type === "system" && message.subtype === "compact_boundary") {
      ledger.noteCompaction();
      return;
    }
    if (message.type !== "assistant") return;
    const spawning = spawningCallOfMessage(message);
    const turnCause = attribution.keepalive ? conversationv1.VendorCallCause.KEEPALIVE : spendCauseOf(running);
    let agent = MAIN_AGENT;
    let cause = turnCause;
    if (spawning !== undefined) {
      const spawn = ledger.spawnOf(spawning);
      agent = { chain: spawning, agent: conversationv1.VendorCallAgent.SUBAGENT, subagentType: spawn?.subagentType ?? UNSTATED_SUBAGENT_TYPE };
      cause = spawn?.cause ?? turnCause;
    }
    const retry = running.kind === "send" && ledger.retries(running.send.turnId);
    ledger.countMessage(message, agent, cause, coldNowMs(), retry);
    const content = (message.message as { content?: unknown } | undefined)?.content;
    if (!Array.isArray(content)) return;
    for (const block of content as readonly { type?: unknown; id?: unknown; name?: unknown; input?: unknown }[]) {
      // A SendMessage is noted too: its cause moves onto the agent it resumes
      // once the resume's task names that agent (`noteResumedSpend`).
      if (block.type !== "tool_use" || typeof block.id !== "string" || !(spawnsSubagent(String(block.name)) || block.name === SEND_MESSAGE_TOOL)) continue;
      const type = (block.input as { subagent_type?: unknown } | undefined)?.subagent_type;
      ledger.noteSpawn(block.id, typeof type === "string" && type !== "" ? type : undefined, cause);
    }
  }

  /**
   * A RESUMED SUBAGENT'S CALLS ARE SPENT UNDER THE CAUSE OF THE SEND THAT
   * RESUMED IT. The resumed run's calls name the agent's spawning call, never
   * the send, so the send's cause is moved onto the agent at the resume's
   * `task_started`, once the fold names the agent the task runs (by its own
   * join, or by the store's answer awaited before this).
   */
  function noteResumedSpend(message: SdkMessage): void {
    if (message.type !== "system" || message.subtype !== "task_started") return;
    const raw = message as unknown as { readonly task_id?: unknown; readonly tool_use_id?: unknown };
    if (typeof raw.task_id !== "string" || typeof raw.tool_use_id !== "string") return;
    const known = deps.fold.taskAgent(raw.task_id);
    if (known.kind !== "named" || known.agent.value === raw.tool_use_id) return;
    measurements.vendorSpend.noteResume(raw.tool_use_id, known.agent.value);
  }

  /** The spend cause of the vendor turn RUNNING, as the turn was stated when it opened. */
  function spendCauseOf(running: VendorTurn): conversationv1.VendorCallCause {
    const ledger = measurements.vendorSpend;
    switch (running.kind) {
      case "send":
        return ledger.causeOfTurn(running.send.turnId) ?? (running.send.keepalive ? conversationv1.VendorCallCause.KEEPALIVE : conversationv1.VendorCallCause.UNSTATED);
      case "vendor":
        return adopted?.spendCause ?? conversationv1.VendorCallCause.VENDOR_STARTED;
      case "unknown":
        for (const uuid of running.uuids) {
          const cause = ledger.causeOfTurn(uuid);
          if (cause !== undefined) return cause;
        }
        return conversationv1.VendorCallCause.UNSTATED;
      case "unstated":
        return open?.spendCause ?? adopted?.spendCause ?? conversationv1.VendorCallCause.UNSTATED;
    }
  }

  async function probeContextUsage(): Promise<void> {
    await probeVendorFact(pushes, query, {
      component: CONTEXT_USAGE_COMPONENT,
      call: "getContextUsage",
      read: (active) => active.getContextUsage(),
      take: (usage) => {
        pushes.push(contextUsageUpdate(usage));
        noteSkillFiles(skillFilesOf(usage));
      },
    }, closedBySession);
  }

  /**
   * THE PLAN USAGE READINGS ARE SERIAL like the context's, so a slow read
   * can never land after a later one and leave the older figure drawn.
   */
  const planUsageProbe = new SerialProbe(() => probePlanUsage());

  function pushPlanUsage(): Promise<void> {
    return planUsageProbe.run();
  }

  /**
   * Read the account's plan usage (conversation.v1.SessionPlanUsage). The
   * transcript scan is ALWAYS skipped: it is what made the retired
   * `account_usage` sample cost each CLI about 18 CPU-seconds a read.
   */
  async function probePlanUsage(): Promise<void> {
    await probeVendorFact(pushes, query, {
      component: PLAN_USAGE_COMPONENT,
      call: "usage_EXPERIMENTAL_MAY_CHANGE_DO_NOT_RELY_ON_THIS_API_YET",
      read: (active) => active.usage_EXPERIMENTAL_MAY_CHANGE_DO_NOT_RELY_ON_THIS_API_YET({ skipBehaviors: true }),
      take: (answer) => {
        const update = planUsageUpdate(answer);
        if (update !== undefined) pushes.push(update);
      },
    }, closedBySession);
  }

  /**
   * Re-read the pulled session facts, after something that could have changed
   * them.
   *
   * Failures here are the probes' own business: each already turns its
   * exception into a stated arm or a `SessionFault`, so nothing is swallowed
   * and a probe that cannot answer does not take the turn end down with it.
   */
  async function reprobeSessionFacts(): Promise<void> {
    if (standingDown) return;
    await pushMcpServerStatus();
    // THE CATALOG IS PULLED LIKE THE REST, so it is re-read like the rest. It
    // was read exactly once, at StartSession, which made a single refusal there
    // two permanent things at once: a session with no model list to offer, and
    // an unhealthy verdict no later success could lift. A re-read is also the
    // honest answer to a catalog that changed under the account.
    await pushModelCatalog();
    // THE COMMAND CATALOG IS RE-READ WITH THE REST; an unchanged one pushes
    // nothing. A skill installed mid-session does NOT reach it this way: the
    // vendor loads its skills once, at its start (measured 2026-10-23), so
    // that change arrives through the skill watch and a new vendor process
    // (`skillWatch`, SessionSkillsChanged).
    await pushCommandCatalog();
    // The level the vendor sends can move under a turn (a vendor-side model
    // fallback), so it is re-read with the rest.
    await pushAppliedEffort();
  }

  /** Re-read the account's model list, and state the health of that read. */
  async function pushModelCatalog(): Promise<void> {
    await probeVendorFact(pushes, query, {
      component: MODEL_CATALOG_COMPONENT,
      call: "supportedModels",
      read: (active) => active.supportedModels(),
      take: (models) => {
        modelCatalog = modelOptions(models);
      },
    }, closedBySession);
  }

  /**
   * Read the runtime's slash-command catalog and state it on the session stream.
   *
   * NEVER REJECTS: a read that fails is a `SessionFault` on the catalog's own
   * component, which the next read that answers lifts. An unchanged catalog is
   * dropped by the push table, so a re-read states only a change.
   */
  async function pushCommandCatalog(): Promise<void> {
    await probeVendorFact(pushes, query, {
      component: COMMAND_CATALOG_COMPONENT,
      call: "supportedCommands",
      read: (active) => active.supportedCommands(),
      take: (commands) => {
        // A BYPASSING SESSION MUST NOT CARRY THE MERGE-QUEUE SKILL: its start
        // switched the skill off, and a catalog still listing it means the
        // switch did not take, so the agent can read the rules it bypasses.
        const active = sessionProfile();
        if (active.kind === "agent" && active.landing === "bypassing_queue" && commands.some((command) => command.name === MERGE_QUEUE_SKILL)) {
          LOGGER.error(
            { skill: MERGE_QUEUE_SKILL, landing: active.landing, commands: commands.length, detail: `the catalog still lists ${MERGE_QUEUE_SKILL}` },
            "a bypassing session lists the merge-queue skill its start switched off",
          );
        }
        catalogCommands = commands;
        stateCommandCatalog("commands_read");
      },
    }, closedBySession);
  }

  /**
   * THE CATALOG IS TWO READINGS JOINED. The command rows come from
   * `supportedCommands()`, and each skill's file from the context reading
   * (`skillFilesOf`), which name no file and no command respectively. Either
   * can land first, so each keeps its last answer and every landing of either
   * restates the joined catalog; the push table drops an unchanged one.
   */
  let catalogCommands: readonly SlashCommandLike[] | undefined;
  let catalogSkillFiles: SkillFiles = new Map();

  /** The skill files the context reading just stated, joined onto the catalog. */
  function noteSkillFiles(files: SkillFiles): void {
    // Every context reading lists the skills, and most list the same files.
    if (sameSkillFiles(files, catalogSkillFiles)) return;
    catalogSkillFiles = files;
    // A catalog not yet read is stated by its own read, files and all.
    if (catalogCommands === undefined) return;
    stateCommandCatalog("skill_files_read");
  }

  /** State the catalog the last command rows and skill files make. */
  function stateCommandCatalog(cause: "commands_read" | "skill_files_read"): void {
    if (catalogCommands === undefined) {
      throw new Error("session: the command catalog was stated before its commands were read");
    }
    const catalog = commandCatalogOf(catalogCommands, catalogSkillFiles);
    const changed = pushes.push(commandCatalogUpdate(catalog));
    LOGGER.debug(
      { commands: catalog.commands.length, skill_files: catalogSkillFiles.size, changed, cause },
      "stated the runtime's slash-command catalog",
    );
  }

  /** Probe every declared mcp server's health and state each one. */
  async function pushMcpServerStatus(): Promise<void> {
    await probeVendorFact(pushes, query, {
      component: MCP_STATUS_COMPONENT,
      call: "mcpServerStatus",
      read: (active) => active.mcpServerStatus(),
      take: (statuses) => {
        for (const status of statuses) pushes.push(mcpUpdate(status));
      },
    }, closedBySession);
  }

  /**
   * THE NEWEST RATE-LIMIT EVENT OF EACH WINDOW, which the usage-limit retry
   * reads its schedule from: only an event names the window that refused and
   * its verdict, which the plan-usage read (`probePlanUsage`) never states.
   */
  const rateLimitReadings = new Map<string, RateLimitReading>();

  function noteRateLimitEvent(message: SdkMessage): void {
    if (message.type !== "rate_limit_event") return;
    const info = message.rate_limit_info;
    const name = info.rateLimitType;
    if (name === undefined) return;
    rateLimitReadings.set(name, {
      name,
      status: info.status,
      ...(info.resetsAt === undefined ? {} : { resetsAtMs: info.resetsAt * 1000 }),
    });
  }


  /** The five declared healths, each its own arm. */
  function mcpUpdate(status: McpServerStatusLike): conversationv1.SessionUpdate {
    const health = ((): conversationv1.SessionMcpServer["health"] => {
      switch (status.status) {
        case "connected":
          return { case: "connected", value: create(conversationv1.SessionMcpServerConnectedSchema, {}) };
        case "failed":
          return {
            case: "failed",
            value: create(conversationv1.SessionMcpServerFailedSchema, { error: status.error ?? "" }),
          };
        case "needs-auth":
          return { case: "needsAuth", value: create(conversationv1.SessionMcpServerNeedsAuthSchema, {}) };
        case "pending":
          return { case: "pending", value: create(conversationv1.SessionMcpServerPendingSchema, {}) };
        case "disabled":
          return { case: "disabled", value: create(conversationv1.SessionMcpServerDisabledSchema, {}) };
      }
    })();
    return create(conversationv1.SessionUpdateSchema, {
      update: {
        case: "mcpServer",
        value: create(conversationv1.SessionMcpServerSchema, { name: status.name, health }),
      },
    });
  }

  function modelOptions(models: readonly ModelInfoLike[]): conversationv1.ModelOption[] {
    // A CATALOG ROW THAT NAMES NO MODEL IS NOT AN OPTION. The vendor's catalog
    // can carry a row whose `value` is the synthetic marker or empty — the
    // "let the CLI pick" pseudo-entry — and normalizeModel collapses both to
    // "no model override". Such a row is unselectable (SetModel would refuse it
    // as not naming a model), so it is dropped HERE, at the producer, and never
    // reaches SessionStarted.model_catalog. The webapp keeps its own guard as
    // defense in depth, but the daemon should never be served one to begin
    // with.
    const selectable = models.filter((model) => {
      if (normalizeModel(model.value) !== "") return true;
      LOGGER.debug(
        { value: model.value, display_name: model.displayName },
        "the vendor offered a catalog row that names no model; it is not selectable and is omitted",
      );
      return false;
    });
    return selectable.map((model) =>
      create(conversationv1.ModelOptionSchema, {
        model: create(conversationv1.AgentModelSchema, { name: model.value }),
        displayName: model.displayName,
        description: model.description,
        // Capabilities are stated only where the vendor declared them: an
        // absent `supportsEffort` is "not stated", not "unsupported".
        ...(model.supportsEffort === undefined &&
        model.supportsAdaptiveThinking === undefined &&
        model.supportsFastMode === undefined &&
        model.supportsAutoMode === undefined &&
        model.resolvedModel === undefined
          ? {}
          : {
              capabilities: create(conversationv1.ModelCapabilitiesSchema, {
                supportsAdaptiveThinking: model.supportsAdaptiveThinking === true,
                supportsFastMode: model.supportsFastMode === true,
                supportsAutoMode: model.supportsAutoMode === true,
                ...(model.resolvedModel === undefined
                  ? {}
                  : {
                      resolvedModel: create(conversationv1.AgentModelSchema, {
                        name: model.resolvedModel,
                      }),
                    }),
                effortSupport:
                  model.supportsEffort === true
                    ? {
                        case: "effortSupported",
                        value: create(conversationv1.ModelEffortSupportedSchema, {
                          levels: (model.supportedEffortLevels ?? []).map(effortLevelOf),
                        }),
                      }
                    : {
                        case: "effortUnsupported",
                        value: create(conversationv1.ModelEffortUnsupportedSchema, {}),
                      },
              }),
            }),
      }),
    );
  }

  // -- the message loop -----------------------------------------------------

  async function onSdkMessage(vendorMessage: SdkMessage): Promise<void> {
    // AFTER THE WHOLE MESSAGE, on every return: it may have changed the
    // vendor's state, or closed the keep-alive slot that hid it, and either
    // changes the served level. A `finally` around the body rather than a
    // wrapper, so the loop reaches its next read in the same steps as before.
    try {
      // THE VENDOR'S ECHO OF A USER MESSAGE, BEFORE ANYTHING ELSE READS IT
      // (engine/replays.ts). The echo of one of the shim's own sends is dropped
      // here, so asking for echoes (`--replay-user-messages`) changes nothing
      // any other reading of the stream sees; a prompt typed on claude.ai is
      // taken to the turn it starts or joins.
      if (isReplay(vendorMessage)) {
        noteReplay(vendorMessage);
        return;
      }
      // THE TASK'S KIND, TAKEN ONCE, before anything reads it: the live table
      // below and the fold read the same restated `task_type`, so a monitor the
      // vendor typed as a shell is a monitor to both (convert/detached.ts
      // `restateTaskMessage`).
      const message = deps.fold.restateTaskMessage(vendorMessage);
      // BEFORE THE FOLD. A rewind the vendor refused reaches us as this message,
      // and recovering here is what keeps the refusal out of the feed and the
      // prompt alive. A recovered message is consumed: the query it arrived on is
      // already closed and the prompt already re-delivered on its replacement.
      if (await noteRewindOutcome(message)) return;
      // WHAT IT SAYS OF A PEER SEND AWAITING ADMISSION: queued, or held.
      peerAdmissions.observe(message);
      // THE SEND IT ANSWERS, BY ITS ECHO, TAKEN ONCE (engine/sends.ts). Every
      // turn attribution below reads this one verdict, never what is "open".
      const verdict = sends.attribute(message);
      // THE TAG, TAKEN ONCE. Everything below reads this one answer: the fold
      // writes it into every row (the writer stores nothing tagged), and the push
      // plane drops every tagged session fact.
      const attribution = keepaliveScope.attribute(message, verdict);
      if (!attribution.keepalive) updateGaps.heard();
      // A STOP RESULT THE SHIM ALREADY ANSWERED ITSELF is folded into nothing:
      // the stopped turn has its terminal, and the ledger above has already
      // seen the vendor turn end.
      if (verdict.ended && !attribution.keepalive && dropLateStopResult(verdict)) return;
      // A TURN THE VENDOR ABSORBED ENDS BEFORE THE SEND THAT ABSORBED IT GOES ON,
      // so its terminal is its last row and the send's rows follow it.
      // Awaited ONLY when there is something to conclude or adopt, so an
      // ordinary message reaches the fold in the same step it always did.
      if (verdict.absorbed.length > 0) await concludeAbsorbedTurns(verdict);
      // A SEND THE VENDOR ENDED WITHOUT RUNNING IT ends its turn unrun, or
      // hands its join back to the daemon (engine/sends.ts, a dropped send).
      if (verdict.dropped.length > 0) await concludeDroppedSends(verdict, commandLifecycleOf(message)?.state);
      // A JOIN THE VENDOR STARTED PAST A STOPPED TURN takes the slot before its
      // first frame is charged.
      openJoinStartedPastStoppedTurn(verdict.turn);
      // A turn the keep-alive's own rewind set off is the keep-alive's: tagged,
      // never adopted (engine/keepalive.ts `attribute`).
      if (verdict.openedVendorTurn && !attribution.keepalive) await adoptVendorTurn(message, verdict);
      // A PROMPT TYPED ON claude.ai THAT WAITED FOR ITS TURN joins the turn this
      // frame names, when no adoption took it.
      if (remotePromptsWaiting.length > 0 && !attribution.keepalive) foldWaitingRemotePrompts(verdict.turn);
      // AFTER THE ADOPTION, so a response that opens a vendor turn is that
      // turn's answer.
      if (!attribution.keepalive) {
        const served = servedOpenTurn();
        if (served !== undefined) responseWait.heard(served.id.value, message);
      }
      // AFTER the adoption: the adopting message's own instant is the new
      // turn's, so it must not lift the bound its prompt is placed at.
      noteMainRecordInstant(message);
      noteRewindBoundary(message);
      notePreInitMessage(message);
      noteIdentityFacts(message, attribution);
      noteVendorState(message);
      noteMainApiResponse(message, attribution, verdict.turn);
      noteVendorCall(message, attribution, verdict.turn);
      noteRateLimitEvent(message);
      noteCacheRequest(message);
      settleStartOnBlockingHook(message);
      settleStartOnErrorResult(message);
      noteDetachedWork(message, attribution, verdict.turn);
      networkResume.observe(message);
      const reach = networkReach(message);
      if (reach !== undefined) noteNetworkReach(reach);
      // A RESUMED SUBAGENT THIS PROCESS NEVER SAW SPAWN IS NAMED BY THE STORE,
      // before the fold, which cannot await: the pairing of its vendor task
      // locator with its agent is the sidecar's, on record since the agent first
      // ran. Awaited HERE, inside the one serial message loop, so no later
      // message can be folded ahead of this one.
      // A TASK MESSAGE THE FOLD CANNOT TYPE IS TYPED BY THE STORE first, the same
      // way and for the same reason: only a start states a kind, and a
      // notification after a restart or a keep-alive rewind follows no start
      // this process saw. Asked BEFORE the agent, whose ask needs the kind.
      // A NOTIFICATION NAMES NO CALL, and one whose start only a predecessor
      // process saw is joined to its unit by the store, asked before the kind
      // (whose ask needs the call) and the agent.
      const awaitingCall = deps.fold.taskAwaitingCall(message, foldContext(attribution, verdict.turn));
      if (awaitingCall !== undefined) await callFromStore(awaitingCall);
      const awaitingKind = deps.fold.taskAwaitingKind(message, foldContext(attribution, verdict.turn));
      if (awaitingKind !== undefined) await kindFromStore(awaitingKind.taskId, awaitingKind.unit);
      const awaitingAgent = deps.fold.taskAwaitingAgent(message, foldContext(attribution, verdict.turn));
      if (awaitingAgent !== undefined) await agentFromStore(awaitingAgent, "announcement");
      noteResumedSpend(message);
      // A SUBAGENT WHOSE SPAWN THIS PROCESS NEVER SAW (a nested spawn) has its
      // commission WAITED FOR, never awaited here: only the sidecar reads its
      // spawn, and holding this loop for it would hold every message behind it.
      const awaitingCommission = deps.fold.taskAwaitingCommission(message, foldContext(attribution, verdict.turn));
      if (awaitingCommission !== undefined) awaitCommissionFromStore(awaitingCommission);
      converterDefectThisMessage = false;
      // WHAT IT SAYS OF AN ASK THE VENDOR WITHDREW (Remote Control), before the
      // fold, so the ask's settlement lands ahead of the rows that proved it.
      gate.noteVendorMessage(message);
      const output = deps.fold.onSdkMessage(message, foldContext(attribution, verdict.turn));
      const stopped = message.type === "result" && !attribution.keepalive ? stopCommand?.turn : undefined;
      if (message.type === "result" && !attribution.keepalive) {
        retireStopCommand("the stopped turn's result was folded");
        failedCompactionError = undefined;
      }
      if (converterDefectThisMessage) {
        LOGGER.logVerbose({}, "this message was refused; the converter's window stays open");
      }
      // THE RETRY IS DECIDED BEFORE THE TERMINAL IS WRITTEN, so the terminal
      // itself states the retry it is promised (AgentFailure.retry_promised):
      // the schedule rides the session stream, which no consumer can order
      // against this one. The message's reach was read above, which is what
      // the decision reads the network fault for.
      if (output.turnEnded !== undefined && !attribution.keepalive) {
        const promise = vendorErrorRetry.turnEnded(shimTurnOf(verdict.turn), output.turnEnded.frame);
        if (promise !== undefined) stampRetryPromise(output.turnEnded.frame, promise);
      }
      const entries = [...output.entries];
      noteForegroundUnits(entries);
      shellRunStarts.note(entries);
      if (entries.length > 0) deps.persistence.write(entries);
      serveSessionUpdates(entries);
      // AFTER THE STOPPED TURN'S TERMINAL IS WRITTEN, its join takes the slot.
      if (stopped !== undefined) openJoinBehindStoppedTurn(stopped);
      // THE ANCHOR, AND ONLY FROM WHAT MAY BE ONE. The whole message goes in; the
      // rewind itself refuses everything that is not an assistant record of the
      // open real turn (see engine/keepalive.ts).
      noteConversationRecord(message, recordTurn(attribution, verdict.turn));
      if (output.turnEnded === undefined) return;
      if (!attribution.keepalive) {
        updateGaps.turnEnded();
        responseWait.turnEnded();
      }
      // THE TURN IS THE UNIT OF RECOVERY. A defective turn is degraded for its
      // WHOLE length: the messages that follow the refused one are the same
      // turn's own remainder, and recovering on the next of them closed the
      // window a millisecond after opening it — before any consumer could
      // observe it, and while the turn that lost a record was still running. So
      // the window closes only at the end of a turn that refused nothing.
      if (!converterDefectThisTurn) noteConverterHealthy();
      converterDefectThisTurn = false;
      // A non-keep-alive terminal's retry was decided before it was written,
      // above; a keep-alive's failure is stated here.
      if (attribution.keepalive) stateKeepaliveFailure(output.turnEnded.frame);
      await endVendorTurn(verdict.turn);
    } finally {
      refreshVendorActivity("vendor_message");
    }
  }

  /**
   * A keep-alive turn ended: a failed one is stated on the session stream as
   * the keep-alive's answer (engine/keepalive.ts `keepaliveFailed`). PUSHED
   * HERE, never through the served plane, which drops every keep-alive-tagged
   * fact; a lapse the request moved was restated from its assistant record,
   * ahead of this on the same stream.
   */
  function stateKeepaliveFailure(frame: conversationv1.AgentFrame): void {
    const failed = keepaliveFailed(frame);
    if (failed === undefined) return;
    LOGGER.info(
      { detail: failed.update.case === "keepaliveFailed" ? failed.update.value.detail : undefined },
      "the keep-alive's turn ended in a failure; it is stated as the keep-alive's answer",
    );
    pushes.push(failed);
  }

  /** The shim turn a vendor turn answers, or absence when it answers none of ours. */
  function shimTurnOf(running: VendorTurn): string | undefined {
    switch (running.kind) {
      case "send":
        return running.send.turnId;
      case "vendor":
        return adopted?.id.value;
      case "unknown":
      case "unstated":
        return undefined;
    }
  }

  /**
   * A vendor turn's result: close the shim turn it answered, BY THE SEND ITS
   * ECHO NAMED. A result that answers the keep-alive closes the keep-alive; one
   * that answers a daemon or network-resume send closes that send's turn; one
   * that ends a vendor-started turn closes the adopted turn. Nothing else is
   * closed: a vendor turn the keep-alive or a StartTurn waited behind leaves
   * the send slot open for the answer still to come.
   */
  async function endVendorTurn(running: VendorTurn): Promise<void> {
    switch (running.kind) {
      case "send":
        if (joins.some((join) => join.turn.id.value === running.send.turnId)) {
          // A JOIN'S SEND RAN AS ITS OWN TURN, which ended while the join still
          // waits: no path took it out of the waiting joins when it started.
          // The ledger concludes every send the vendor passed over, and a
          // stopped turn's owed result is retired when the join starts, so
          // the slot's turn left and the join opened before its first frame;
          // reaching here means that chain broke (cee-triage-skill,
          // 2026-11-30: such joins stood forever, and wedged the teardown).
          throw new Error(
            `shim session: the vendor turn answering join ${running.send.turnId} ended while the join still waits; ` +
              "a join whose send runs must leave the waiting joins when it starts, and this is unreachable",
          );
        }
        if (open?.id.value === running.send.turnId) {
          await closeTurn(open);
          return;
        }
        break;
      case "vendor":
        if (adopted !== undefined) {
          await closeTurn(adopted);
          return;
        }
        break;
      case "unknown":
      case "unstated":
        break;
    }
    // THE REQUEST ID DIES WITH ITS VENDOR TURN even when no shim turn closes
    // (a killed turn's stop result, a turn answering nothing of ours): carrying
    // it past the end would attribute idle records to an answered request.
    clearRequestId();
    LOGGER.debug(
      { vendor_turn: running.kind, send_turn: running.kind === "send" ? running.send.turnId : "" },
      "a vendor turn ended that closes no open turn",
    );
  }

  /**
   * ONE VENDOR RECORD, BOOKED WHEREVER RECORDS ARE COUNTED: the keep-alive
   * rewind's anchor and span, and the fork point. Both take a record by the
   * same test (`conversationRecordUuid`), so they can never disagree about
   * which messages are records of the conversation.
   */
  function noteConversationRecord(message: SdkMessage, turn: RecordTurn | undefined): void {
    rewind.noteRecord(message, turn);
    const uuid = conversationRecordUuid(message);
    if (uuid !== undefined && turn !== undefined && !turn.keepalive) forkPoints.noteRecord(turn.turnId, uuid);
  }

  /**
   * ONE SEND, BOOKED AS A RECORD under its client uuid, so the rewind's span
   * and the fork point both count it. The vendor files the send as a `user`
   * record under that uuid, or, folded in mid-turn, as a `queued_command`
   * attachment whose `source_uuid` it is; the stream never shows that
   * attachment's own uuid, so the client uuid is the token, and the fork
   * resolves it against the transcript (engine/fork-session.ts
   * `recordOfToken`).
   */
  function noteSendRecord(uuid: string, turn: RecordTurn, behindAnchor = false): void {
    rewind.noteSend(uuid, turn, behindAnchor);
    if (turn.keepalive) return;
    if (behindAnchor) forkPoints.noteRecordBehind(turn.turnId, uuid);
    else forkPoints.noteRecord(turn.turnId, uuid);
  }

  /**
   * WHETHER THE TRANSCRIPT FILES A SEND'S RECORD BEFORE THE REWIND ANCHOR.
   * A fold is reported when the vendor first STAMPS it (a turn's first reply,
   * its thinking_tokens, its result), which can be after the reply that
   * answered it became the anchor; the transcript position, not the report,
   * says where the record lies. Only a record the transcript shows before the
   * anchor is behind it: any other case (no anchor, no transcript yet, a
   * record either side does not hold) keeps it in the span, so a rewind can
   * never discard a prompt the transcript might hold past the anchor.
   */
  function sendRecordIsBehindAnchor(token: string): boolean {
    const anchor = rewind.anchorUuid();
    const current = identity;
    if (anchor === undefined || current === undefined) return false;
    const file = transcriptPath(deps.env.configDir, deps.env.cwd, current.vendorSessionId);
    if (!existsSync(file)) {
      LOGGER.debug({ token, anchor, file }, "no transcript to place a folded join in; it is booked after the rewind anchor");
      return false;
    }
    const records = forkableRecords(file);
    const placed = recordOfToken(records, token);
    const at = placed === undefined ? -1 : records.findIndex((record) => record.uuid === placed);
    const anchorAt = records.findIndex((record) => record.uuid === anchor);
    if (at < 0 || anchorAt < 0) {
      LOGGER.debug({ token, anchor, file, token_found: at >= 0, anchor_found: anchorAt >= 0 }, "a folded join or the rewind anchor is not in the transcript; the join is booked after the anchor");
      return false;
    }
    return at < anchorAt;
  }

  /**
   * The turn a vendor record arrived under, as the rewind anchor and its span
   * need it: the turn its echo attributes it to. A genuine vendor-started turn
   * is real conversation and anchors like any real turn (engine/keepalive.ts);
   * a turn answering a stop a rewind caused is tagged, and never anchors.
   */
  function recordTurn(attribution: KeepaliveAttribution, running: VendorTurn): RecordTurn | undefined {
    // A keep-alive-tagged record of a VENDOR turn is one the keep-alive's own
    // rewind set off: keep-alive material, though its send did not start it.
    if (attribution.keepalive) {
      // A tagged VENDOR turn is a rewind's consequence, whichever send the
      // rewind was performed for: the keep-alive's turn when one is open, else
      // the real turn waiting on it.
      if (running.kind === "vendor") return { turnId: open?.id.value ?? "", keepalive: true, consequence: true };
      return open?.keepalive === true ? { turnId: open.id.value, keepalive: true } : undefined;
    }
    const turn = turnFor(false, running);
    return turn === undefined ? undefined : { turnId: turn.value, keepalive: false, adopted: running.kind === "vendor" };
  }

  /**
   * THE VENDOR STARTED A TURN ON ITS OWN, AND THE SHIM ADOPTS IT.
   *
   * The vendor runs turns no StartTurn asked for: a background subagent's
   * hand-back arriving makes the main Zettely, and a background task's
   * notification does the same. Such a turn used to run with no turn open
   * here, so its frames and its terminal carried no turn id, and every
   * consumer that tracks the running turn -- the daemon's session watcher,
   * prompt queue, footer and roster, the feed's turn ending and final answer
   * -- never learned it ran.
   *
   * SO THIS IS THE ONE PATH A VENDOR TURN WITH NO TURN OPEN TAKES. On the
   * turn's first main-thread REPLY frame (or its result, when it produced
   * none), with no turn in the slot, no keep-alive attribution and no stopped
   * turn still owed its result, the shim mints a turn id and writes a
   * `PromptOrigin.VENDOR_STARTED` prompt row as the turn's first row, ahead
   * of everything the turn goes on to produce on the same ordered plane. A
   * consumer therefore sees the turn open before any of its rows, and the
   * turn's terminal carries its id like any queued turn's.
   *
   * THE REPLY, NOT THE PREAMBLE. A vendor turn's `init`, its hooks and the
   * peer message that drove it carry nothing that says a turn is running, and
   * detached work's frames (task lifecycles, a background subagent's stream)
   * run between turns without starting one. A top-level reply or a result is
   * only ever emitted inside a vendor turn, so only those adopt.
   */
  async function adoptVendorTurn(message: SdkMessage, verdict: SendVerdict): Promise<void> {
    if (!verdict.openedVendorTurn) return;
    // THE STOPPED TURN'S TAIL IS NOT A NEW TURN. A kill clears the slot before
    // the vendor's stop result arrives, and a stop result that names no send is
    // that turn's own terminal (turnFor charges it to the stopped turn).
    if (stopCommand !== undefined && message.type === "result") return;
    if (adopted !== undefined) {
      // The ledger opens a vendor-started turn only once the last vendor turn
      // ended, and that end closed the adopted turn: one still standing is an
      // invariant break. Its end is written rather than lost.
      LOGGER.error(
        { turn_id: adopted.id.value, detail: "a vendor-started turn opened while the last adopted turn still stood" },
        "an adopted turn was still open when the vendor started another; it is concluded before the next is adopted",
      );
      await concludeAbsorbed(adopted);
    }
    // A PROMPT TYPED ON claude.ai IS WHAT STARTED IT, when one waits: the
    // first waiting is the turn's own prompt, and any other waiting beside it
    // was merged into the same turn by the vendor.
    const remote = remotePromptsWaiting.shift();
    const turn = mintAdoptedTurn(remote === undefined ? conversationv1.VendorCallCause.VENDOR_STARTED : causeOfOrigin(conversationv1.PromptOrigin.REMOTE_CONTROL), remote);
    adopted = turn;
    noteTurnSpend(turn);
    cadence?.pause();
    writeAdoptedPrompt(
      turn,
      remote === undefined
        ? "the vendor started a turn with no send of the shim's answering"
        : "a prompt typed on claude.ai started a turn",
      messageKind(message),
      remote,
    );
    if (remote !== undefined) foldWaitingRemotePrompts({ kind: "vendor" });
  }

  /**
   * THE LATEST MAIN-THREAD VENDOR RECORD INSTANT seen, epoch ms (0: none yet).
   * The main thread's records are emitted in order, so every record of a turn
   * the vendor starts next is at or after this instant: it is the bound an
   * adopted turn's prompt is placed at (see {@link adoptedPromptPlace}).
   */
  let lastMainRecordMs = 0;
  /** The last ordinal a place can state (`ConversationPlace.ordinal` is a uint32). */
  const LAST_ORDINAL = 0xffff_ffff;

  /** Lift the main-thread bound to MESSAGE's own instant, when it states one. */
  function noteMainRecordInstant(message: SdkMessage): void {
    if (spawningCallOfMessage(message) !== undefined) return;
    const at = recordTimestampMs(message);
    if (at !== undefined && at > lastMainRecordMs) lastMainRecordMs = at;
  }

  /**
   * WHERE AN ADOPTED TURN'S PROMPT SITS: after every row placed at the last
   * main-thread record's instant and before every row of the turn it opens.
   * Its rows are placed by their vendor records' instants (convert/place.ts),
   * all at or after that bound, so the prompt takes the bound's LAST ordinal.
   * The observation clock it used to read was later than those records
   * whenever the shim lagged the vendor, and a replay then walked the turn's
   * rows before its prompt. With no main record seen yet there is no vendor
   * bound, and the writer's observation clock places it.
   */
  function adoptedPromptPlace(): RecordPlace | undefined {
    return lastMainRecordMs > 0 ? { atMs: lastMainRecordMs, ordinal: LAST_ORDINAL } : undefined;
  }

  /**
   * The id of a turn no StartTurn stands behind. A turn a prompt typed on
   * claude.ai opened runs under that prompt's own record uuid, which
   * `promptVendorUuid` answers verbatim, so a rollback finds the prompt by
   * its turn as it finds one the shim sent; any other is shim-minted.
   */
  function mintAdoptedTurn(spendCause: conversationv1.VendorCallCause, remote?: RemotePrompt): OpenTurn {
    // NOT `newUuid`: that minter names SENDS, whose uuids the vendor echoes
    // back, and a turn id must never shift which uuid a send carries.
    const turn = create(conversationv1.TurnIdSchema, { value: remote?.uuid ?? `adopted-${randomUUID()}` });
    return { id: turn, keepalive: false, adopted: true, startedAtMs: deps.nowMs(), spendCause };
  }

  /**
   * The `PromptOrigin.VENDOR_STARTED` prompt row that opens an ADOPTED turn,
   * written as the turn's first row. Shared by a turn the vendor started on its
   * own ({@link adoptVendorTurn}) and the turn the shim itself asks of the main
   * agent to resume a network-killed subagent ({@link deliverNetworkResume}),
   * so the two cannot announce a turn differently.
   */
  function writeAdoptedPrompt(turn: OpenTurn, cause: string, firstMessage: string, remote?: RemotePrompt): void {
    const agentId = requireIdentity().agentId;
    // A REMOTE PROMPT'S ROW SAYS WHAT WAS SAID (PROMPT_ORIGIN_REMOTE_CONTROL);
    // a turn the vendor started on its own has nobody's words (VENDOR_STARTED).
    const prompt = buildPrompt(
      turn.id,
      agentId,
      remote?.said ?? create(conversationv1.UserSaidSchema, { content: create(conversationv1.UserContentSchema, {}) }),
      remote === undefined ? conversationv1.PromptOrigin.VENDOR_STARTED : conversationv1.PromptOrigin.REMOTE_CONTROL,
    );
    const place = adoptedPromptPlace();
    const entry = promptEntry(prompt, agentId, false);
    deps.persistence.write([place === undefined ? entry : { ...entry, recordPlace: place }]);
    // THE REMOTE PROMPT IS A RECORD OF THE TURN IT OPENED, booked where every
    // record is (the rewind's anchor and span, the fork point).
    if (remote !== undefined) {
      noteConversationRecord(remote.message, { turnId: turn.id.value, keepalive: false, adopted: true });
    }
    LOGGER.info(
      {
        turn_id: turn.id.value,
        place_at_ms: place?.atMs ?? "observed",
        cause,
        first_message: firstMessage,
        origin: remote === undefined ? "vendor_started" : "remote_control",
        remote_prompt_uuid: remote?.uuid ?? "",
        vendor_session_id: identity?.vendorSessionId ?? "",
        send_slot: open === undefined ? "" : open.keepalive ? "keepalive" : open.id.value,
      },
      remote === undefined
        ? "adopted a turn the vendor started on its own; it runs as a real turn under a shim-minted id"
        : "adopted a turn a prompt typed on claude.ai started; it runs as a real turn under a shim-minted id",
    );
  }

  /**
   * THE VENDOR ECHOED A USER MESSAGE (engine/replays.ts). The shim's own send
   * and a foreign message that is no person's prompt are dropped; a prompt
   * typed on claude.ai is stated to the send ledger, so the frames answering
   * it are its turn's, and then:
   *   - while a vendor turn runs, the vendor folded it into that turn: its
   *     row is written there with `folded_into`, and it opens no turn;
   *   - between turns, it is what starts the next turn (or a send of ours
   *     the vendor merged it with), and it waits for that turn's first
   *     attributed frame.
   */
  function noteReplay(message: SdkUserMessageReplay): void {
    const replay = classifyReplay(message, ownSends);
    if (replay.kind === "own") {
      LOGGER.logVerbose({ client_uuid: replay.uuid }, "dropped the vendor's echo of one of the shim's own sends");
      return;
    }
    if (replay.kind === "other") {
      LOGGER.debug(
        { client_uuid: replay.uuid, why: replay.why },
        "dropped the vendor's echo of a message the shim did not send that is no person's prompt",
      );
      return;
    }
    if (!remoteControl.enabled) {
      // warn: a decision because a person's prompt the shim never sent can only have come over a bridge the shim did not turn on (a vendor setting), and it is adopted rather than lost.
      LOGGER.warn(
        { client_uuid: replay.uuid },
        "the vendor ran a person's prompt the shim did not send while Remote Control is off here; it is adopted as a remote prompt",
      );
    }
    sends.foreign(replay.uuid);
    const prompt: RemotePrompt = { uuid: replay.uuid, said: replay.said, message };
    const running = sends.current();
    const into = running.kind === "send" || running.kind === "vendor" ? turnFor(false, running) : undefined;
    if (into !== undefined) {
      writeRemoteFolded(prompt, into, running);
      return;
    }
    if (remotePromptsWaiting.length >= REMOTE_PROMPTS_WAITING_BOUND) {
      const dropped = remotePromptsWaiting.shift();
      LOGGER.error(
        {
          client_uuid: dropped?.uuid ?? "",
          waiting: REMOTE_PROMPTS_WAITING_BOUND,
          detail: "a remote prompt's echo comes at its turn's start, and the turn's first reply follows it",
        },
        "too many prompts typed on claude.ai waited for a turn that never started; the oldest is dropped unrecorded",
      );
    }
    remotePromptsWaiting = [...remotePromptsWaiting, prompt];
    LOGGER.info(
      { client_uuid: replay.uuid, waiting: remotePromptsWaiting.length, send_slot: open?.id.value ?? "" },
      "a prompt typed on claude.ai arrived ahead of its turn; the turn's first frame says which turn it is",
    );
  }

  /**
   * The waiting remote prompts join the turn `running` names, when it names
   * one this session holds: each is written folded into it. With no such turn
   * they keep waiting.
   */
  function foldWaitingRemotePrompts(running: VendorTurn): void {
    if (running.kind !== "send" && running.kind !== "vendor") return;
    const into = turnFor(false, running);
    if (into === undefined) return;
    const waiting = remotePromptsWaiting;
    remotePromptsWaiting = [];
    for (const prompt of waiting) writeRemoteFolded(prompt, into, running);
  }

  /**
   * A remote prompt the vendor took into the running turn `into`: its
   * `PROMPT_ORIGIN_REMOTE_CONTROL` row, naming that turn, under a shim-minted
   * id. It opens no turn of its own.
   */
  function writeRemoteFolded(prompt: RemotePrompt, into: conversationv1.TurnId, running: VendorTurn): void {
    const agentId = requireIdentity().agentId;
    const row = create(conversationv1.AgentPromptSchema, {
      id: mintAdoptedTurn(causeOfOrigin(conversationv1.PromptOrigin.REMOTE_CONTROL)).id,
      agent: agentId,
      said: prompt.said,
      origin: conversationv1.PromptOrigin.REMOTE_CONTROL,
      foldedInto: into,
    });
    deps.persistence.write([promptEntry(row, agentId, false)]);
    noteConversationRecord(prompt.message, { turnId: into.value, keepalive: false, adopted: running.kind === "vendor" });
    LOGGER.info(
      { client_uuid: prompt.uuid, prompt_id: row.id?.value ?? "", folded_into: into.value, running: running.kind },
      "a prompt typed on claude.ai was folded into the running turn; it opens no turn of its own",
    );
  }

  /**
   * THE TURNS THE VENDOR ABSORBED INTO ANOTHER (engine/sends.ts): a
   * vendor-started turn that folded one of the shim's sends in, or a send the
   * vendor consumed into another send's turn. Its own result will never come,
   * so each is concluded here, before the absorbing send's rows.
   */
  async function concludeAbsorbedTurns(verdict: SendVerdict): Promise<void> {
    // AN ABSORBED JOIN LEAVES THE WAITING JOINS FIRST, so a slot turn concluded
    // below opens the join the vendor runs now as its own turn, never one it
    // already absorbed (whose send the ledger retired, so a batch headed by it
    // is refused). Its row is written LAST, once the turn it went into holds
    // the slot, so that turn's prompt row precedes it.
    const folded: Join[] = [];
    for (const absorbed of verdict.absorbed) {
      const join = absorbed.kind === "send" ? joins.find((waiting) => waiting.turn.id.value === absorbed.send.turnId) : undefined;
      if (join === undefined) continue;
      joins = joins.filter((waiting) => waiting !== join);
      folded.push(join);
    }
    for (const absorbed of verdict.absorbed) {
      if (absorbed.kind === "send" && folded.some((join) => join.turn.id.value === absorbed.send.turnId)) continue;
      const turn = absorbedShimTurn(absorbed);
      if (turn === undefined) {
        LOGGER.debug(
          { absorbed: absorbed.kind, send_turn: absorbed.kind === "send" ? absorbed.send.turnId : "" },
          "the vendor absorbed a turn this shim no longer holds open; nothing to conclude",
        );
        continue;
      }
      await concludeAbsorbed(turn);
    }
    openJoinStartedPastStoppedTurn(verdict.turn);
    for (const join of folded) noteJoinFolded(join, turnFor(false, verdict.turn));
  }

  /**
   * THE VENDOR STARTED A WAITING JOIN WHILE THE TURN IT JOINED STILL OWES ITS
   * STOP RESULT. The vendor runs its commands in order, so a stopped turn's
   * result comes before the next command starts; once a join starts, that
   * result will never come (the vendor never ran the stopped turn). The shim
   * concludes the stopped turn itself ({@link concludeStoppedTurn}), and the
   * join takes the slot as its own turn, so its frames and its result are its
   * own. Nothing happens for any other frame.
   */
  function openJoinStartedPastStoppedTurn(running: VendorTurn): void {
    if (running.kind !== "send" || running.retired) return;
    const waiting = joins[0];
    if (waiting?.turn.id.value !== running.send.turnId || open !== undefined) return;
    if (!stopResultOwed(waiting.into)) return;
    const measuredMs = stopWaitedMs();
    LOGGER.error(
      {
        turn_id: waiting.turn.id.value,
        joined_turn: waiting.into.id.value,
        detail: "the vendor answers a stop before it starts its next command; the stopped turn never ran",
      },
      "the vendor started a prompt sent to join a stopped turn whose stop result never came; the join runs as its own turn",
    );
    concludeStoppedTurn("the vendor started the next command; the stopped turn's result will never come");
    LOGGER.error(
      {
        turn_id: waiting.into.id.value,
        bound_ms: STOP_RESULT_BOUND_MS,
        measured_ms: measuredMs,
        detail: "the vendor started its next command before it answered the stop; the shim concluded the interrupted turn itself",
      },
      "concluded a stopped turn whose stop result the vendor passed over for its next command: the shim wrote its interrupted terminal",
    );
    openJoinAsOwnTurn("the vendor started it past a stopped turn whose stop result never came");
  }

  /**
   * THE SENDS THE VENDOR ENDED WITHOUT RUNNING THEM (engine/sends.ts): a
   * waiting join is withdrawn, so the daemon holds it again and re-delivers
   * it; the slot's turn or the adopted turn is concluded as a skipped send's
   * is, which frees its slot (and opens a join waiting on it as its own
   * turn). The ledger reports only open sends, and every open send is one of
   * those, so any other is an invariant violation.
   */
  async function concludeDroppedSends(verdict: SendVerdict, state: string | undefined): Promise<void> {
    for (const send of verdict.dropped) {
      const join = joins.find((waiting) => waiting.turn.id.value === send.turnId);
      if (join !== undefined) {
        withdrawGivenBackJoin(join, `the vendor stated the prompt waiting to join the running turn ${state ?? "ended"} without running it`);
        continue;
      }
      if (open?.id.value === send.turnId) {
        await concludeAbsorbed(open);
        continue;
      }
      if (adopted?.id.value === send.turnId) {
        await concludeAbsorbed(adopted);
        continue;
      }
      throw new Error(
        `shim session: the vendor dropped the send of turn ${send.turnId}, which neither waits to join nor holds a slot`,
      );
    }
  }

  /** The shim turn an absorbed vendor turn is, when the shim still holds it. */
  function absorbedShimTurn(absorbed: AbsorbedTurn): OpenTurn | undefined {
    if (absorbed.kind === "vendor") return adopted;
    return open?.id.value === absorbed.send.turnId ? open : undefined;
  }

  /** Write an absorbed turn's terminal and close it like any ended turn. */
  async function concludeAbsorbed(turn: OpenTurn): Promise<void> {
    if (identity !== undefined) {
      const context: FoldContext = {
        ...foldContext({ keepalive: turn.keepalive, endsKeepalive: false }),
        turnId: turn.id,
      };
      const output = deps.fold.concludeAbsorbedTurn(context, `absorbed-${turn.id.value}`);
      if (output.entries.length > 0) deps.persistence.write([...output.entries]);
    }
    await closeTurn(turn);
  }

  /**
   * THE WATCHSESSION PLANE'S ONE FILTER over what the fold produced.
   *
   * A session fact the keep-alive turn produced — its rate-limit reading, its
   * usage — is neither stored nor pushed: the tag on the entry is the whole
   * decision, so no reader downstream has to ask.
   */
  function serveSessionUpdates(entries: readonly PersistEntry[]): void {
    for (const entry of entries) {
      if (entry.item.kind !== "session_update") continue;
      if (entry.keepalive) {
        LOGGER.logVerbose(
          { arm: entry.item.update.update.case },
          "a session fact the keep-alive turn produced is never pushed (nor stored)",
        );
        continue;
      }
      const arm = entry.item.update.update.case ?? "";
      if (OWNED_ARMS.has(arm)) continue;
      pushes.push(entry.item.update);
    }
  }

  /**
   * The vendor's own name for one message: `type`, or `type:subtype`.
   *
   * The one reading of "what kind of thing was that", shared by the pre-`init`
   * ledger and the failed start's record, so the two cannot describe the same
   * message differently.
   */
  function messageKind(message: SdkMessage): string {
    const subtype = (message as { subtype?: unknown }).subtype;
    return typeof subtype === "string" && subtype !== "" ? `${message.type}:${subtype}` : message.type;
  }

  /** Remember a message that arrived while a start was still pending. */
  function notePreInitMessage(message: SdkMessage): void {
    if (startReject === undefined) return;
    if (preInitKinds.length >= PRE_INIT_KINDS_KEPT) {
      preInitKindsDropped += 1;
      return;
    }
    preInitKinds.push(messageKind(message));
  }

  /** Keep the tail of the vendor child's stderr, bounded. */
  function noteVendorStderr(chunk: string): void {
    if (chunk === "") return;
    const joined = vendorStderrTail + chunk;
    vendorStderrTail =
      joined.length <= VENDOR_STDERR_KEPT ? joined : joined.slice(joined.length - VENDOR_STDERR_KEPT);
    LOGGER.debug({ characters: chunk.length }, "the vendor child wrote to stderr");
  }

  /** Remember how the vendor child ended, for the death record. */
  function noteVendorExit(exit: VendorEnd): void {
    vendorExit = exit;
    LOGGER.debug(
      {
        vendor_exit_code: exit.code ?? -1,
        vendor_exit_signal: exit.signal ?? "",
        vendor_spawn_errno: exit.spawnErrno ?? "",
      },
      "the vendor child ended",
    );
  }

  /**
   * WHAT THE SHIM KNOWS ABOUT A DEAD VENDOR, ALL OF IT, IN ONE PLACE.
   *
   * The SDK's own wording describes the STREAM ending; the exit code, the
   * signal and the child's last words describe the PROCESS, and on 2026-09-14
   * none of the three was anywhere on the record — the shim reported
   * `getContextUsage failed`, then that the transport was not ready for
   * writing, then that the query was gone, and the immediate cause could not
   * be recovered afterwards from any log.
   */
  function vendorDeathFields(): Record<string, string | number> {
    return {
      // -1 AND "" FOR ABSENCE, NOT OMISSION. A field that disappears when
      // there is no answer makes "the child exited 0" and "no child ever
      // ended" the same record, and those are opposite diagnoses.
      vendor_exit_code: vendorExit?.code ?? -1,
      vendor_exit_signal: vendorExit?.signal ?? "",
      vendor_spawn_errno: vendorExit?.spawnErrno ?? "",
      vendor_stderr: vendorStderrTail.trim(),
    };
  }

  /**
   * A START'S DETAIL CARRIES THE VENDOR'S OWN WORDS WHEN THERE ARE ANY.
   *
   * The shim's reason states what the shim observed; the child's stderr states
   * what the vendor decided. Both, in that order, because a reader who sees
   * only the first cannot tell a refused resume from a slow one.
   */
  function withVendorStderr(reason: string): string {
    const said = vendorStderrTail.trim();
    return said === "" ? reason : `${reason}; the vendor said: ${said}`;
  }

  /**
   * WHAT A START THAT WAITED THE WHOLE BOUND OUT IN SILENCE SHOULD BE TOLD.
   *
   * The bound is for SILENCE, and silence has one grounded explanation and one
   * grounded companion, both worth naming in the refusal because neither is
   * visible anywhere else:
   *
   *   - THE CHILD ANSWERED NO CONTROL REQUEST EITHER. The start no longer
   *     waits for `init` — it settles on one control round-trip, whose own
   *     bound (LIVE_SIGNAL_TIMEOUT_MS) is what a wedged child normally trips. Reaching THIS bound
   *     means even that round-trip neither answered nor failed, so the child
   *     is not merely quiet on its stdout: it is not serving at all.
   *   - AN UNTRUSTED WORKSPACE IS A DEGRADED ONE. It does not hang, but its
   *     permission allowlists are dropped, so a reader here should confirm the
   *     entry `trust.ts` writes is present.
   *
   * NAMED ONLY WHEN THE EVIDENCE FITS: a child that wrote to stderr, or that
   * emitted anything beyond its `SessionStart` hooks, has a more specific story
   * and this one would talk over it.
   */
  function silentStartReason(timeoutMs: number): string {
    const bound = `the vendor neither answered a control request nor said anything within ${timeoutMs}ms`;
    const onlyHooks = preInitKinds.every((kind) => kind.startsWith("system:hook_"));
    if (!onlyHooks || preInitKindsDropped > 0 || vendorStderrTail.trim() !== "") return bound;
    const configFile = `${deps.env.configDir}/${VENDOR_CONFIG_FILE}`;
    const seen = preInitKinds.length === 0 ? "nothing at all" : "only its SessionStart hook events";
    return (
      `${bound}: it emitted ${seen} and wrote nothing to stderr. The start settles on one ` +
      "control round-trip, so a child this quiet is not serving its control channel at all. " +
      `Also confirm projects[${JSON.stringify(trustRoot(deps.env.cwd))}].` +
      `${TRUST_KEY} is true in ${configFile}: an untrusted workspace still runs, but with its ` +
      "permission allowlists silently dropped."
    );
  }

  /**
   * A RESULT THAT IS AN ERROR, BEFORE THE SESSION EVER OPENED.
   *
   * The vendor answers an opening it cannot honour with a `result` carrying
   * `is_error` — a refused resume, an exhausted budget, an execution error in
   * its own bring-up — and then has nothing further to say. That result IS the
   * start's answer, so relaying it at once is what keeps {@link INIT_TIMEOUT_MS}
   * a bound on SILENCE rather than a bound on every kind of failure.
   */
  function settleStartOnErrorResult(message: SdkMessage): void {
    const reject = startReject;
    if (reject === undefined) return;
    if (message.type !== "result") return;
    if (!message.is_error) return;
    const said =
      message.subtype === "success" ? message.result : message.errors.join("; ");
    // AUTH FAILURES AT START LAND HERE, before the session ever opened. When the
    // opening refusal is a credential rejection or a model/resource-not-found,
    // record the one greppable diagnostic line with the ACCOUNT (config-dir) the
    // failing token belonged to and the model in effect — the only way to tell a
    // clobbered/expired token apart from an account/scope mismatch after the
    // fact. NO CREDENTIAL VALUE IS LOGGED: the config-dir is a path, the sentence
    // is redacted of any token shape. The error reject below is untouched.
    const startStatus = (message as unknown as { api_error_status?: number | null })
      .api_error_status;
    const startHttpStatus = typeof startStatus === "number" ? startStatus : undefined;
    const startText = said ?? "";
    const verdict = openingErrorVerdict(startHttpStatus, startText);
    const startKind = verdict.kind;
    if (startKind === "shim.vendor.auth_rejected" || startKind === "shim.vendor.model_missing") {
      LOGGER.info(
        {
          operation: startKind,
          subtype: message.subtype,
          http_status: startHttpStatus,
          vendor_message: redactVendorMessage(startText),
          claude_config_dir: deps.env.configDir,
          model: effectiveModel === "" ? undefined : effectiveModel,
        },
        "the shim observed a vendor API failure while opening the session; recording the status, message, account config-dir and model for diagnosis",
      );
    }
    LOGGER.error(
      {
        subtype: message.subtype,
        detail: said,
        http_status: startHttpStatus,
        operation: startKind,
        retry: verdict.retry,
      },
      "the vendor answered the session's opening with an error result; the start is refused with its own text",
    );
    reject(
      new VendorStartError(
        `the vendor ended the session's opening with an error result (${message.subtype}): ${said}`,
        verdict.retry,
        undefined,
        verdict.cause,
        verdict.apiFailure,
      ),
    );
  }

  /**
   * THE QUERY ENDED BEFORE `init`, SO THE START IS SETTLED NOW.
   *
   * A child that exits, a stream that ends, an iterator that throws: each is a
   * conclusive answer already in hand, and waiting {@link INIT_TIMEOUT_MS} out
   * on top of it buys nothing and costs the daemon its whole bring-up. The
   * bound survives for the one case it was written for — a vendor that is
   * genuinely still there and genuinely silent.
   */
  function settleStartOnQueryEnd(detail: string): void {
    const reject = startReject;
    if (reject === undefined) return;
    // RETRYABLE: a child that exited or a stream that ended before it was
    // ready says nothing about whether the next one will.
    //
    // ...UNLESS THE CHILD NEVER SPAWNED because its binary is missing or not
    // executable: that errno is structured, and it will be the same next time.
    const errno = vendorExit?.spawnErrno;
    const deterministic = errno !== undefined && UNSPAWNABLE_ERRNOS.has(errno);
    reject(
      new VendorStartError(
        `the vendor query ended before its init message: ${detail}`,
        deterministic ? "rejected" : "retryable",
      ),
    );
  }

  /**
   * The session facts a message states about the vendor itself.
   *
   * A KEEP-ALIVE'S FACTS ARE NOT SERVED. The model it was answered on and the
   * fast-mode state its result restates are pushed to WatchSession as changes
   * — the footer's chips — so under the keep-alive tag only the request id,
   * which joins the shim's own log records, is taken.
   */
  function noteIdentityFacts(message: SdkMessage, attribution: KeepaliveAttribution): void {
    if (message.type === "system" && message.subtype === "init") {
      setClaudeSessionId(message.session_id);
      recordAgentBinaryVersion(message.claude_code_version);
      // WHERE THE INIT FACTS LAND NOW. The start settles on a proven-live
      // control round-trip, so this message usually arrives WITH THE FIRST
      // TURN, long after `SessionStarted` was answered. Each fact is therefore
      // applied through the same notifier a mid-session change uses, so a
      // consumer that was told the start's values is told when init disagrees
      // with them; a fact init merely restates pushes nothing.
      LOGGER.info(
        {
          vendor_session_id: message.session_id,
          model: message.model,
          permission_mode: message.permissionMode,
          agent_binary_version: message.claude_code_version,
          after_start: started,
        },
        started
          ? "the vendor announced its init with the first turn; applying the facts it carries to the live session"
          : "the vendor announced its init before the start settled",
      );
      noteReportedModel(message.model);
      notePermissionMode(fromVendorPermissionMode(message.permissionMode));
      noteFastMode(
        (message as { fast_mode_state?: unknown }).fast_mode_state,
        (message as { fast_mode_disabled_reason?: unknown }).fast_mode_disabled_reason,
      );
      if (identity !== undefined && message.session_id !== identity.vendorSessionId) {
        inBackground("a rotation of the conversation's id", rotate(message.session_id));
      }
      startResolve?.();
      return;
    }
    if (message.type === "result") {
      if (attribution.keepalive) return;
      // EVERY RESULT RESTATES IT, which is the only way a flip mid-session is
      // ever seen: the vendor announces the change nowhere else.
      noteFastMode(
        (message as { fast_mode_state?: unknown }).fast_mode_state,
        (message as { fast_mode_disabled_reason?: unknown }).fast_mode_disabled_reason,
      );
      return;
    }
    if (message.type === "assistant") {
      // THE ASSISTANT MESSAGE IS THE ONLY PLACE THE VENDOR NAMES ITS REQUEST.
      // Stamping it here puts request_id on every record of the rest of this
      // turn, which is what joins a shim record to the vendor call it came
      // from. A message that carries none leaves the standing stamp alone: an
      // absent field is the vendor not saying, never a new request.
      const requestId = (message as { request_id?: unknown }).request_id;
      if (typeof requestId === "string" && requestId !== "") setRequestId(requestId);
      if (attribution.keepalive) return;
      // A SUBAGENT'S MODEL IS NEVER THE SESSION'S. A subagent defined on
      // another model (a Haiku listener, say) streams its own assistant
      // messages here, and adopting their `message.model` would flip the
      // session's chip, and every later authoritative field, to the
      // subagent's model for as long as it runs.
      if (spawningCallOfMessage(message) !== undefined) return;
      // UNSOLICITED CHANGES ARE STILL CHANGES: nothing called SetSessionModel,
      // so this message is the only evidence the swap happened.
      noteReportedModel((message.message as { model?: unknown } | undefined)?.model);
      return;
    }
    if (message.type === "conversation_reset") {
      // `conversation_reset` SIGNALS a rotation; it does not name the id the
      // session rotates to. Evidence, from the real /clear capture: this
      // message's own `session_id` is still the OLD id, and its
      // `new_conversation_id` is a third uuid NOTHING later uses -- no
      // transcript is written under it, no init announces it, and no resume
      // takes it. The id the session actually moves to is announced by the
      // SECOND `system:init` that follows, and repeated by the next turn's
      // init; the branch above performs the rotation when it arrives.
      //
      // Writing `new_conversation_id` as the new identity would publish a
      // SessionIdentityRotated naming an id that does not exist, link the
      // vendor id to nothing, and hand the daemon a resume handle the vendor
      // would refuse.
      LOGGER.debug(
        { previous: identity?.vendorSessionId ?? "", signalled: message.new_conversation_id },
        "the vendor reset the conversation; awaiting the init that names the id it rotated to",
      );
      return;
    }
    if (message.type === "system" && message.subtype === "model_refusal_fallback") {
      // THE VENDOR'S OWN ANNOUNCEMENT OF THE SWAP. `SessionUpdate.model_changed`
      // is stated "by SetSessionModel, or by the vendor … so one place is
      // authoritative", so the fallback record folds into the SAME fact rather
      // than an arm of its own — the proto retired the model-fallback arm.
      //
      // Stated FROM THE RECORD and not only from the fallback leg's assistant
      // message: the record arrives first, and a fallback whose retry produces
      // no assistant message at all would otherwise never move the chip.
      // `noteReportedModel` is idempotent, so the assistant message that
      // follows restates nothing, and a fallback naming the model ALREADY in
      // effect states nothing — the fact is that the effective model CHANGED.
      noteReportedModel((message as { fallback_model?: unknown }).fallback_model);
      return;
    }
    if (message.type === "system" && message.subtype === "compact_boundary") {
      // The boundary is the compaction's end: its cut (the fold's) carries
      // the identity; the live start signal's tracker closes with it.
      liveCompaction.take();
    }
    if (message.type === "system" && message.subtype === "status") {
      if (message.status === "compacting") {
        // The vendor compacts on its own when the window fills. The status
        // message is the START signal so a surface can draw the in-progress
        // state; the ContextCut page line below is the end. Both carry the
        // compaction's identity (its first status's uuid; the vendor's
        // re-sends keep it), because they travel on different streams and a
        // consumer must tell a late start signal from a new compaction.
        const id = liveCompaction.begin(typeof message.uuid === "string" ? message.uuid : "");
        pushes.push(
          create(conversationv1.SessionUpdateSchema, {
            update: {
              case: "compacting",
              value: create(conversationv1.SessionCompactingSchema, compactionIdField(id)),
            },
          }),
        );
      }
      // `compact_result`/`compact_error` ride the STATUS message, not init.
      //
      // A SUCCESS is deliberately NOT reported from here: the figures a
      // `ContextCompacted` needs (the summary, the token delta, the duration)
      // are on the vendor's own `compact_boundary` record, which the fold maps,
      // and a page line built here would have to state them as zeroes — a
      // sentinel the contract forbids. A FAILURE has no boundary record at all,
      // so this is its only producer, and its one field is fully stated.
      if (message.compact_result === "failed") {
        failedCompactionError = message.compact_error ?? "the vendor's compaction failed";
        writeContextCut(contextCutFailed(failedCompactionError, liveCompaction.take()));
      }
    }
  }

  /** Repair a conversation's transcript, and its backup with it, before the vendor reads it. */
  function repairConversation(vendorSessionId: string): void {
    repairEmptyErrorResults(
      transcriptPath(deps.env.configDir, deps.env.cwd, vendorSessionId),
      backupPath(deps.env.stateDir, workspaceKey, vendorSessionId),
    );
  }

  async function rotate(newVendorSessionId: string): Promise<void> {
    const current = identity;
    if (current === undefined || current.vendorSessionId === newVendorSessionId) return;
    const previous = current.vendorSessionId;
    forkPoints.reset(`the conversation rotated from ${previous} to ${newVendorSessionId}`);
    pushes.push(await current.rotate(newVendorSessionId));
    setClaudeSessionId(newVendorSessionId);
    backupTranscript({
      transcript: transcriptPath(deps.env.configDir, deps.env.cwd, previous),
      stateDir: deps.env.stateDir,
      workspaceKey,
      vendorSessionId: previous,
    });
  }

  /**
   * Track the units in flight, so `DetachForeground` can tell its four refusals
   * apart.
   *
   * Read off the FOLD's own frames and not off the raw SDK blocks: a consumer
   * addresses a unit by the `AgentActivityId` it was shown, so the table has to
   * be keyed by exactly that, and the `item` arm carries the kind in the same
   * vocabulary the refusals speak.
   */
  function noteForegroundUnits(entries: readonly PersistEntry[]): void {
    for (const entry of entries) {
      if (entry.item.kind !== "frame") continue;
      const frame = entry.item.frame;
      if (frame.result.case !== "update") continue;
      const update = frame.result.value.update;
      // A DENIAL THE FOLD PRODUCED is still a denial this shim has to remember:
      // the policy and undecidable arms never reach the gate's ask, and the
      // `tool_result` that follows them must be recognised as the relayed deny
      // rather than as a call that ran. Relayed into the gate's one memory so
      // `deniedCall` does not depend on which half saw the denial.
      if (update.case === "permission") {
        const result = update.value.result;
        if (result.case === "success" && result.value.decision.case === "denied") {
          gate.noteVendorDenial(update.value.gatedCall?.value ?? "");
        }
        continue;
      }
      if (update.case !== "activity") continue;
      const activity = update.value;
      const item = activity.item;
      // THE MAIN AGENT'S OWN, of a real turn: a keep-alive's rows are never
      // served, and a subagent's items run inside its own feed item.
      if (!entry.keepalive && identity !== undefined && entry.agentId?.value === identity.agentId.value) {
        openActivity.note(entry.turn?.value, activity);
      }
      // AN ANNOUNCEMENT IS A PROMISE THE ID IS ADDRESSABLE. `created_agent_id`
      // is the key a consumer draws a container under and opens its own
      // WatchAgent on — the daemon does exactly that, the instant it sees the
      // spawn. Recording it here is what lets that watch be answered before the
      // subagent's first row exists, and it is the ONLY record for a
      // SYNCHRONOUS subagent, which runs inside the turn and is never a task.
      if (item.case === "subagent" && item.value.result.case === "start") {
        const created = item.value.result.value.createdAgentId?.value ?? "";
        if (created !== "") announcedAgents.add(created);
      }
      // THE ADJACENCY the IDE-diagnostics join is made on. Remembered from the
      // fold's own frames, so the id is the one the diagnostics report has to
      // name -- the unit a consumer was shown.
      if (item.case === "write" || item.case === "edit") {
        const activityId = activity.activityId;
        // THE KIND IS REMEMBERED WITH THE ID. The report rides the remembered
        // unit's OWN arm, so a write's findings can only reach
        // `AgentWrite.diagnostics` if this says the change was a write.
        if (activityId !== undefined && activityId.value !== "") {
          lastChange = { unit: activityId, kind: item.case };
        }
      }
      foreground.note(activity.activityId?.value ?? "", item.case ?? "", activitySettled(item));
    }
  }

  function noteDetachedWork(message: SdkMessage, attribution: KeepaliveAttribution, running: VendorTurn): void {
    if (message.type === "user") {
      // A TOOL RESULT CAN STATE THE MOVE: a `Bash` result naming a
      // `backgroundTaskId` says its foreground task left the turn, which is
      // one of the three statements the shared rule reads.
      live.onToolResult(message.tool_use_result);
      pushLiveWorkLevel("tool_result");
      return;
    }
    if (message.type !== "system") return;
    switch (message.subtype) {
      case "task_started":
        // THE SPAWNING TURN IS THE ONE THE MESSAGE IS ATTRIBUTED TO, so a
        // forced kill of that turn stops exactly the work it started.
        live.onTaskStarted(message, turnFor(attribution.keepalive, running)?.value);
        break;
      case "task_updated":
        live.onTaskUpdated(message);
        break;
      case "task_notification":
        live.onTaskNotification(message);
        break;
      case "background_tasks_changed":
        live.onLevel(message);
        break;
      default:
        break;
    }
    pushLiveWorkLevel(message.subtype);
  }

  /**
   * THE ONE WRITER OF {@link open}.
   *
   * The shim's own turn leaving the send slot — a keep-alive or the
   * network-resume prompt, by its own result, an abandoned beat, the query's
   * death, a teardown or a kill — is the moment a `StartTurn` waiting behind it
   * may go (engine/turn.ts), so every way out goes through here and the release
   * cannot be forgotten on any of them.
   */
  /**
   * THE TURN'S SPEND CAUSE, noted where it takes the send slot, is adopted, or
   * joins the running turn: every vendor call answering it is counted under
   * that cause (engine/vendor-spend.ts).
   */
  function noteTurnSpend(turn: OpenTurn): void {
    measurements.vendorSpend.noteTurn(turn.id.value, turn.spendCause);
  }

  function setOpen(turn: OpenTurn | undefined): void {
    const left = open;
    open = turn;
    if (turn !== undefined) noteTurnSpend(turn);
    if (left === undefined || left === turn || !isShimTurn(left)) return;
    // THE KEEP-ALIVE'S REWIND WATCH ENDS WITH IT. The watch holds the send to
    // re-deliver if the vendor refuses the anchor; once the keep-alive has left
    // the slot a refusal can no longer be about it, and a watch left standing
    // would re-deliver the KEEP-ALIVE — client uuid and all — under the real
    // turn that opens next.
    if (left.keepalive && rewindWatch?.keepalive === true) {
      LOGGER.debug(
        { keepalive_turn: left.id.value, resume_session_at: rewindWatch.anchorUuid },
        "the keep-alive left the turn slot; its rewind watch ends with it",
      );
      rewindWatch = undefined;
    }
    const end = shimTurnEnd;
    shimTurnEnd = undefined;
    end?.resolve();
  }

  /**
   * Take `turn` out of whichever slot holds it — the send slot or the adopted
   * turn's — and retire its send, if the ledger still holds it open, so a late
   * echo of it (a killed turn's stop result) is still recognized as ours. The
   * keep-alive cadence beats again once neither slot holds a turn.
   */
  function releaseTurn(turn: OpenTurn): void {
    if (open === turn) {
      setOpen(undefined);
      sends.forget(turn.id.value, "its turn left the slot");
      // THE JOIN THE TURN NEVER FOLDED IS THE VENDOR'S NEXT TURN, and it takes
      // the slot in the same step the turn leaves it, so nothing -- a beat, a
      // StartTurn -- can come between them. A STOPPED turn leaves the slot
      // before its stop result arrives (engine/turn.ts), so its join waits for
      // that result instead ({@link openJoinBehindStoppedTurn}): opened here,
      // the join's own rows and terminal would come ahead of the stopped
      // turn's, and the turn it joined would stand in flight under a join that
      // already ended (merge-queue-stall-triage, 2026-11-16).
      if (joins[0]?.into === turn) {
        if (stopResultOwed(turn)) {
          LOGGER.debug(
            { turn_id: joins[0].turn.id.value, joined_turn: turn.id.value },
            "the turn a prompt waits to join was stopped; the join waits for its stop result",
          );
        } else {
          openJoinAsOwnTurn("the turn it waited to join left the send slot");
        }
      }
    } else {
      if (adopted === turn) adopted = undefined;
      sends.forget(turn.id.value, "its turn left the slot");
    }
    if (open === undefined && adopted === undefined) cadence?.resume();
  }

  /**
   * Whether `turn` was stopped and its stop result is still owed: the vendor
   * answers a stop on a live query with that result, and with no query none
   * can come.
   */
  function stopResultOwed(turn: OpenTurn): boolean {
    return query !== undefined && stopCommand?.turn.value === turn.id.value;
  }

  /**
   * The join waiting on the STOPPED turn `stopped` takes the send slot, once
   * that turn's stop result is folded and written: the join then runs after
   * the turn it joined ended, exactly as it does behind a turn that ended on
   * its own. Nothing happens when no join waits on it (none did, or the
   * vendor folded it in), or when another turn already holds the slot.
   */
  function openJoinBehindStoppedTurn(stopped: conversationv1.TurnId): void {
    if (joins[0]?.into.id.value !== stopped.value || open !== undefined) return;
    openJoinAsOwnTurn("the turn it waited to join was stopped and its stop result was folded");
  }

  /**
   * The first waiting join takes the send slot as its own turn: its prompt row
   * is written as the turn's first row, ahead of anything the vendor answers
   * it with. Every join behind it now waits to join THAT turn, as the rest of
   * the vendor's prompt batch (engine/sends.ts). Returns that turn, or absence
   * when no join waits.
   */
  function openJoinAsOwnTurn(why: string): OpenTurn | undefined {
    const waiting = joins[0];
    if (waiting === undefined) return undefined;
    const behind = joins.slice(1).map((join) => ({ ...join, into: waiting.turn }));
    // THE LEDGER IS ASKED FIRST, so a refusal leaves the session as it was
    // rather than holding a slot turn the ledger does not (cee-triage-skill,
    // 2026-12-01: a half-opened join refused every later KillSession).
    if (behind.length > 0) sends.batched(waiting.turn.id.value, behind.map((join) => join.turn.id.value));
    joins = behind;
    setOpen(waiting.turn);
    // The join runs after the turn it waited on, so its record lies past that
    // turn's every anchor: it is in the span until its own reply anchors.
    noteSendRecord(promptUuid(waiting.turn.id.value), { turnId: waiting.turn.id.value, keepalive: false });
    const agentId = requireIdentity().agentId;
    deps.persistence.write([promptEntry(waiting.prompt, agentId, false)]);
    LOGGER.info(
      {
        turn_id: waiting.turn.id.value,
        joined_turn: waiting.into.id.value,
        why,
        batched_behind: behind.map((join) => join.turn.id.value).join(","),
      },
      "the prompt sent to join a running turn was not folded into it; it runs as its own turn",
    );
    return waiting.turn;
  }

  /**
   * The vendor folded a waiting join into the turn now running: its prompt
   * row is written here, where the vendor took it, naming that turn, and it
   * opens no turn of its own.
   */
  function noteJoinFolded(waiting: Join, into: conversationv1.TurnId | undefined): void {
    if (into === undefined) {
      // The send ledger reports a join absorbed only by a vendor turn that
      // answers a send of ours or one the vendor started, and both are turns
      // this session holds.
      throw new Error(`shim session: the join ${waiting.turn.id.value} was folded into no turn this session holds`);
    }
    joins = joins.filter((join) => join !== waiting);
    // Folded into the running turn: its record is that turn's, placed by
    // where the transcript files it against the anchor, never by when the
    // fold was reported.
    const token = promptUuid(waiting.turn.id.value);
    noteSendRecord(token, { turnId: into.value, keepalive: false }, sendRecordIsBehindAnchor(token));
    const agentId = requireIdentity().agentId;
    const prompt = create(conversationv1.AgentPromptSchema, {
      id: waiting.prompt.id,
      agent: waiting.prompt.agent,
      said: waiting.prompt.said,
      origin: waiting.prompt.origin,
      foldedInto: into,
    });
    deps.persistence.write([promptEntry(prompt, agentId, false)]);
    LOGGER.info(
      { turn_id: waiting.turn.id.value, folded_into: into.value },
      "the vendor folded the prompt sent to join the running turn into it at a tool boundary",
    );
  }

  /** Push a join while the send slot's turn runs; see SessionContext.joinRunningTurn. */
  function joinRunningTurn(
    prompt: conversationv1.AgentPrompt,
    turn: OpenTurn,
    into: OpenTurn,
    sentBy?: shimv1.StartTurnSentBy,
  ): Promise<void> {
    if (open !== into) {
      throw new Error(`shim session: turn ${turn.id.value} was sent to join ${into.id.value}, which is not the send slot's turn`);
    }
    // NO REWIND IS OWED WHILE A REAL TURN RUNS: the obligation is a keep-alive's
    // debt, discharged by the send that opened the running turn. Read as the
    // bare debt, so asking never itself refuses or performs anything.
    const debt = rewind.debt();
    if (debt > 0 && rewind.anchorUuid() !== undefined) {
      throw new Error(
        `shim session: a rewind to ${rewind.anchorUuid()} past ${debt} keep-alive turn(s) is owed while turn ${into.id.value} runs`,
      );
    }
    const queue = prompts;
    if (queue === undefined) throw new Error("shim session: no query is accepting prompts");
    const said = prompt.said;
    if (said === undefined) throw new Error(`shim session: the join ${turn.id.value} carries no prompt`);
    noteTurnSpend(turn);
    const join: Join = { turn, prompt, into };
    // Every waiting join waits on the send slot's turn, which is `into`: a
    // join behind another turn would be a slot this session never held.
    const astray = joins.find((waiting) => waiting.into !== into);
    if (astray !== undefined) {
      throw new Error(`shim session: turn ${astray.turn.id.value} waits to join ${astray.into.id.value}, not the send slot's ${into.id.value}`);
    }
    joins = [...joins, join];
    const peer = sentBy === undefined ? undefined : peerDeclarationOf(sentBy);
    let admitted: Promise<void>;
    try {
      admitted = pushPeerSend(queue, saidContent(said), { uuid: promptUuid(turn.id.value), turnId: turn.id.value, keepalive: false }, true, peer);
    } catch (err) {
      joins = joins.filter((waiting) => waiting !== join);
      throw err;
    }
    // A PROMPT JOINING A TURN IS A PROMPT SUBMITTED, as one opening its own
    // turn is (setOpenTurn): the vendor-error retry chain yields to it, so no
    // retry continues a failed turn after the user's prompt was taken in.
    vendorErrorRetry.promptSubmitted(turn.id.value);
    return admitted.catch((err: unknown) => {
      withdrawRefusedJoin(join, err instanceof Error ? err.message : String(err));
      throw err;
    });
  }

  /**
   * A join the vendor would not queue (a held peer message) is taken back:
   * it waits on no turn, and its send is retired. One the running turn's end
   * already opened as its own turn is released from the slot, recorded at
   * ERROR, since its prompt row is already written for a turn that runs
   * nothing.
   */
  function withdrawRefusedJoin(join: Join, why: string): void {
    takeJoinBack(join, `the vendor did not queue the join: ${why}`);
  }

  /**
   * Take back a join the vendor will never run, WHY naming the reason: it
   * waits on no turn, and its send is retired. One the running turn's end
   * already opened as its own turn is released from the slot, recorded at
   * ERROR, since its prompt row is already written for a turn that runs
   * nothing. Answers whether the session still held the join, either way.
   */
  function takeJoinBack(join: Join, why: string): boolean {
    if (joins.includes(join)) {
      joins = joins.filter((waiting) => waiting !== join);
      sends.forget(join.turn.id.value, why);
      return true;
    }
    if (open === join.turn) {
      LOGGER.error(
        { turn_id: join.turn.id.value, cause: why, detail: "the running turn ended before the vendor gave the join back" },
        "a join taken back had already opened as its own turn; the turn is released",
      );
      releaseTurn(join.turn);
      return true;
    }
    return false;
  }

  /**
   * AN ASK OPENED (PermissionGate.onAskOpened): every prompt still waiting to
   * join the running turn is asked out of the vendor's queue by its send's
   * uuid, because the turn's next tool boundary now lies behind the user's
   * answer (conversation.v1.SessionJoinWithdrawn). The requests are made
   * synchronously, in the tick the ask registers, so each reaches the vendor
   * before anything the user answers can.
   */
  function withdrawJoinsForAsk(): void {
    const active = query;
    if (active === undefined || joins.length === 0) return;
    for (const join of joins) inBackground("a prompt's withdrawal", withdrawJoin(active, join));
  }

  /**
   * Ask the vendor to give back one waiting join. THE VENDOR ARBITRATES: a
   * prompt it still held is cancelled, never runs, and is stated withdrawn; one
   * it already took (folded into the running turn, or dequeued for a turn of
   * its own) is not, and its fate is stated as every join's is. So the prompt
   * leaves by exactly one door.
   */
  async function withdrawJoin(active: QueryLike, join: Join): Promise<void> {
    const fields = { turn_id: join.turn.id.value, running_turn: join.into.id.value };
    let cancelled: boolean;
    try {
      cancelled = await active.cancelAsyncMessage(promptUuid(join.turn.id.value));
    } catch (err) {
      LOGGER.error(
        { ...fields, cause: err instanceof Error ? err.message : String(err) },
        "an ask opened, but the vendor did not answer the request to give back the prompt waiting to join the running turn; it stays queued",
      );
      return;
    }
    if (!cancelled) {
      LOGGER.info(
        fields,
        "an ask opened, but the vendor had already taken in the prompt waiting to join the running turn; its fate is stated as before",
      );
      return;
    }
    withdrawGivenBackJoin(join, "an ask opened before the vendor took the prompt in");
  }

  /**
   * A join the vendor gave back, unrun, is WITHDRAWN: taken back
   * ({@link takeJoinBack}) and stated to the daemon
   * (conversation.v1.SessionJoinWithdrawn), which holds the prompt again and
   * re-delivers it. WHY names how the vendor gave it back. Answers whether
   * the session still held the join; one it no longer held is an invariant
   * violation, recorded at ERROR, and nothing is withdrawn.
   */
  function withdrawGivenBackJoin(join: Join, why: string): boolean {
    if (!takeJoinBack(join, why)) {
      LOGGER.error(
        {
          turn_id: join.turn.id.value,
          running_turn: join.into.id.value,
          cause: why,
          detail: "the vendor gave the join's send back, but it neither waits to join nor holds the send slot",
          invariant_violation: "a join the vendor gave back is one the session still holds",
        },
        "the vendor gave back a prompt waiting to join the running turn that the session no longer held; nothing is withdrawn",
      );
      return false;
    }
    pushes.push(
      create(conversationv1.SessionUpdateSchema, {
        update: {
          case: "joinWithdrawn",
          value: create(conversationv1.SessionJoinWithdrawnSchema, { turn: join.turn.id, into: join.into.id }),
        },
      }),
    );
    LOGGER.info(
      { turn_id: join.turn.id.value, running_turn: join.into.id.value, cause: why },
      "a prompt waiting to join the running turn was given back by the vendor; it is withdrawn",
    );
    return true;
  }

  /** A turn in the send slot the shim sent on its own: its keep-alive, or the network-resume prompt. */
  function isShimTurn(turn: OpenTurn): boolean {
    return turn.keepalive || turn.adopted === true;
  }

  /** Drop the held stop command, if one is held, saying why. */
  function retireStopCommand(why: string): void {
    const held = stopCommand;
    if (held === undefined) return;
    stopCommand = undefined;
    if (stopBound !== undefined) {
      clearTimeout(stopBound.timer);
      stopBound = undefined;
    }
    const retired = stopRetired;
    stopRetired = undefined;
    retired?.resolve();
    LOGGER.debug(
      { turn_id: held.turn.value, command: held.command?.command.case ?? "unstated", why },
      "the held stop command retired",
    );
  }

  /**
   * Arm THE ONE BOUNDED WAIT for the vendor's result of the stop held for
   * `turn`, which has just left its slot ({@link STOP_RESULT_BOUND_MS}). If the
   * bound runs out with the stop still held, the shim concludes the stopped turn
   * itself and lets whatever waited behind it go on, exactly as the vendor's own
   * stop result would have. Nothing is armed when the stop already retired (its
   * result came while the interrupt was being sent), and a wait already armed
   * for the same stop stands.
   */
  function armStopBound(turn: conversationv1.TurnId): void {
    if (stopCommand?.turn.value !== turn.value) {
      LOGGER.debug({ turn_id: turn.value }, "the stopped turn's terminal is already written; no bounded wait is armed");
      return;
    }
    if (stopBound?.turn === turn.value) return;
    if (stopBound !== undefined) clearTimeout(stopBound.timer);
    const issuedAtMs = deps.nowMs();
    const timer = setTimeout(() => {
      stopBound = undefined;
      concludeUnansweredStop(turn, issuedAtMs);
    }, STOP_RESULT_BOUND_MS);
    stopBound = { turn: turn.value, timer, issuedAtMs };
    LOGGER.debug({ turn_id: turn.value, bound_ms: STOP_RESULT_BOUND_MS }, "waiting a bounded time for the vendor's stop result");
  }

  /** How long the held stop has waited for its result, or absence when no bounded wait was armed. */
  function stopWaitedMs(): number | undefined {
    return stopBound === undefined ? undefined : deps.nowMs() - stopBound.issuedAtMs;
  }

  /**
   * The bound ran out with the stop of `turn` still held: the shim concludes the
   * stopped turn, and the join waiting on it, if any, opens as its own turn.
   */
  function concludeUnansweredStop(turn: conversationv1.TurnId, issuedAtMs: number): void {
    const held = stopCommand;
    if (held?.turn.value !== turn.value) return;
    concludeStoppedTurn("the vendor never answered the stop within the bound");
    LOGGER.error(
      {
        turn_id: turn.value,
        bound_ms: STOP_RESULT_BOUND_MS,
        measured_ms: deps.nowMs() - issuedAtMs,
        detail: "the vendor never answered the stop within the bound; the shim concluded the interrupted turn itself",
      },
      "concluded a stopped turn the vendor never answered: the shim wrote its interrupted terminal",
    );
    openJoinBehindStoppedTurn(turn);
  }

  /**
   * THE ONE WRITER OF A STOPPED TURN'S TERMINAL THE VENDOR NEVER ANSWERED: the
   * held stop's turn is concluded `interrupted.by_user`, carrying the command
   * the stop was issued under (an empty one when none was stated), exactly as
   * the vendor's own stop result is folded (convert/terminals.ts), under a
   * coordinate of the shim's own. The turn is remembered so a late stop result
   * for it is dropped ({@link dropLateStopResult}), and the stop command
   * retires, which releases a rollback waiting on it. Answers the concluded
   * turn, or absence when no stop was held.
   */
  function concludeStoppedTurn(why: string): conversationv1.TurnId | undefined {
    const held = stopCommand;
    if (held === undefined) return undefined;
    if (identity !== undefined) {
      const agentId = identity.agentId;
      const coordinate = `stop-unanswered-${held.turn.value}`;
      deps.persistence.write([
        {
          agentId,
          upsertKey: terminalUpsertKey(agentId, coordinate),
          source: {
            vendorUuid: `${coordinate}-${identity.vendorSessionId}`,
            discriminator: "agent_frame.success.interrupted.by_user",
          },
          keepalive: false,
          turn: held.turn,
          item: {
            kind: "frame",
            frame: create(conversationv1.AgentFrameSchema, {
              agentId,
              result: {
                case: "success",
                value: create(conversationv1.AgentSuccessSchema, {
                  outcome: {
                    case: "interrupted",
                    value: create(conversationv1.AgentInterruptedSchema, {
                      cause: {
                        case: "byUser",
                        value: held.command ?? create(conversationv1.AgentInterruptedByUserSchema, {}),
                      },
                    }),
                  },
                }),
              },
            }),
          },
        },
      ]);
    }
    stopConcluded.add(held.turn.value);
    failedCompactionError = undefined;
    retireStopCommand(why);
    return held.turn;
  }

  /**
   * Whether the ended vendor turn `verdict` names is the stop result of a turn
   * the shim already concluded ({@link concludeStoppedTurn}): the result of the
   * stopped turn's own send, or a result no reply named while nothing else
   * runs (the vendor answers a stop that way when the stopped turn had not
   * replied yet). Such a result is dropped, never written as a second
   * terminal, and recorded.
   */
  function dropLateStopResult(verdict: SendVerdict): boolean {
    if (stopConcluded.size === 0) return false;
    let late: string | undefined;
    if (verdict.turn.kind === "send" && stopConcluded.has(verdict.turn.send.turnId)) {
      late = verdict.turn.send.turnId;
    } else if (verdict.turn.kind === "vendor" && verdict.openedVendorTurn && adopted === undefined) {
      late = [...stopConcluded].at(-1);
    }
    if (late === undefined) return false;
    stopConcluded.delete(late);
    LOGGER.info(
      { turn_id: late, attributed: verdict.turn.kind },
      "dropped the vendor's late stop result for a stopped turn the shim already concluded; no second terminal is written",
    );
    return true;
  }

  /**
   * The promise a waiting `StartTurn` holds; absence when the send slot holds
   * no turn of the shim's own (a keep-alive, or the network-resume prompt).
   */
  function shimTurnEnded(): Promise<void> | undefined {
    if (open === undefined || !isShimTurn(open)) return undefined;
    shimTurnEnd ??= settleable();
    return shimTurnEnd.promise;
  }

  /**
   * Close `ended`, whichever slot holds it: the send slot's turn, or the
   * adopted vendor-started turn. The slot is released synchronously, before
   * anything here awaits, so a `StartTurn` waiting behind a shim turn runs
   * ahead of any beat that could take the slot again.
   */
  async function closeTurn(ended: OpenTurn): Promise<void> {
    releaseTurn(ended);
    // THE REQUEST ID DIES WITH ITS TURN. It named the vendor call this turn ran
    // under; carrying it past the end would attribute idle records and the next
    // turn to a request that is already answered.
    clearRequestId();
    // THE KEEP-ALIVE'S DEBT IS COUNTED BEFORE ANYTHING AWAITS. A `StartTurn`
    // waiting behind it runs the moment this function first yields, and its
    // yield obligation must already see the keep-alive it has to rewind past;
    // counted after an await, that prompt would build on keep-alive context.
    if (ended.keepalive) rewind.noteKeepaliveTurn();
    else forkPoints.noteConcluded(ended.id.value, deps.nowMs());
    await applyPendingModel();
    // AFTER THE MODEL: the level is judged by the vendor against the model the
    // next turn runs on, so a model and an effort change queued behind one
    // turn land in that order.
    await applyPendingEffort();
    if (identity !== undefined) {
      backupTranscript({
        transcript: transcriptPath(deps.env.configDir, deps.env.cwd, identity.vendorSessionId),
        stateDir: deps.env.stateDir,
        workspaceKey,
        vendorSessionId: identity.vendorSessionId,
      });
      // THE STOP KEY PARSES ONLY THE TURN IT STOPS: the transcript's index
      // takes in this turn now, while nobody waits on it.
      transcriptIndexOf(identity.vendorSessionId).refresh();
    }
    // ONE RECORD CLOSES EVERY TURN, keep-alive or not, which its keepalive
    // field tells apart.
    const closed = (): void => LOGGER.info({ turn_id: ended.id.value, keepalive: ended.keepalive }, "closed a turn");
    if (ended.keepalive) {
      // A KEEP-ALIVE'S END IS NOBODY'S TURN END. Nothing is pushed for it: the
      // context usage it moved, the title it cannot have changed and the
      // account usage it spent all belong to housekeeping no surface shows, and
      // the next real turn's own end restates every one of them.
      closed();
      return;
    }
    await pushContextUsage();
    // THE TURN SPENT FROM THE ACCOUNT, so its plan usage is re-read.
    await pushPlanUsage();
    pushSessionTitle();
    // A TURN CAN CHANGE WHAT THE PROBES ANSWER. Account usage and mcp health
    // are PULLED from the vendor rather than folded out of the stream, so a
    // session that probed once at StartSession would report the account's
    // windows and its servers' health as they stood before any work happened,
    // and would never notice a server going down or a limit being approached.
    // Awaited, not fired and forgotten: an unawaited probe would race the next
    // turn's own close.
    await reprobeSessionFacts();
    closed();
  }

  /** A model change that waited for the turn to end lands now, and its caller is answered. */
  async function applyPendingModel(): Promise<void> {
    const waiting = pendingModel.take();
    if (waiting === undefined) return;
    try {
      await applyModel(waiting.value);
      waiting.resolve(
        create(shimv1.SetSessionModelResponseSchema, {
          result: {
            case: "success",
            value: create(shimv1.SetSessionModelSuccessSchema, {
              modelChanged: create(conversationv1.SessionModelChangedSchema, {
                effectiveModel: waiting.value,
              }),
            }),
          },
        }),
      );
    } catch (err) {
      // The caller has been waiting for this exact moment, so the vendor's
      // refusal is ITS answer; swallowing it would leave the daemon believing
      // a model change landed that never did.
      waiting.resolve(
        setSessionModelRefused(
          { kind: "vendorRefused" },
          err instanceof Error ? err.message : String(err),
        ),
      );
    }
  }

  /** An effort change that waited for the turn to end lands now, and its caller is answered. */
  async function applyPendingEffort(): Promise<void> {
    const waiting = pendingEffort.take();
    if (waiting === undefined) return;
    waiting.resolve(await effortApplied(waiting.value));
  }

  /**
   * Ask the vendor for `effort` and answer with the outcome. The vendor's
   * refusal IS the answer: swallowing it would leave the daemon drawing a
   * level the session does not run at.
   */
  async function effortApplied(
    effort: conversationv1.AgentEffortLevel,
  ): Promise<shimv1.SetSessionEffortResponse> {
    const active = query;
    if (active === undefined) {
      return setSessionEffortRefused(
        { kind: "noSession" },
        "the session's query ended before the effort change could land",
      );
    }
    try {
      await active.applyFlagSettings({ effortLevel: vendorEffortLevel(effort) });
    } catch (err) {
      const detail = err instanceof Error ? err.message : String(err);
      LOGGER.info({ effort: conversationv1.AgentEffortLevel[effort], cause: detail }, "the vendor refused the effort change");
      return setSessionEffortRefused({ kind: "vendorRefused" }, detail);
    }
    // THE LEVEL IN EFFECT IS THE VENDOR'S TO STATE, read back rather than
    // assumed: it downgrades a level the model lacks, and an environment
    // override (CLAUDE_CODE_EFFORT_LEVEL) keeps the change from applying at
    // all. The success carries what the vendor says, never what was asked.
    const applied = await readAppliedEffort();
    if (applied.kind === "failed") {
      return setSessionEffortRefused(
        { kind: "vendorRefused" },
        `the effort change was sent but the vendor's applied level could not be read: ${applied.detail}`,
      );
    }
    if (applied.kind === "none") {
      LOGGER.info({ effort: conversationv1.AgentEffortLevel[effort] }, "the vendor states it sends no effort level after the change");
      return setSessionEffortRefused(
        { kind: "vendorRefused" },
        "the vendor states it sends no effort level (an environment override may be in force)",
      );
    }
    pushEffortChanged(applied.level);
    LOGGER.info(
      { asked: conversationv1.AgentEffortLevel[effort], effort: conversationv1.AgentEffortLevel[applied.level] },
      "changed the session's reasoning effort",
    );
    return create(shimv1.SetSessionEffortResponseSchema, {
      result: {
        case: "success",
        value: create(shimv1.SetSessionEffortSuccessSchema, {
          effortChanged: create(conversationv1.SessionEffortChangedSchema, { effectiveEffort: applied.level }),
        }),
      },
    });
  }

  /**
   * The level the vendor states its next request sends (`getSettings()`'s
   * `applied.effort`). A failed read is stated as a fault of its own component
   * and cleared by the next good one.
   */
  async function readAppliedEffort(): Promise<
    | { readonly kind: "level"; readonly level: conversationv1.AgentEffortLevel }
    | { readonly kind: "none" }
    | { readonly kind: "failed"; readonly detail: string }
  > {
    const active = query;
    if (active === undefined) return { kind: "failed", detail: "no vendor query is open" };
    try {
      const level = appliedEffortOf(await active.getSettings());
      pushes.resolveComponent(EFFORT_COMPONENT, 0);
      return level === undefined ? { kind: "none" } : { kind: "level", level };
    } catch (err) {
      const detail = err instanceof Error ? err.message : String(err);
      // A READ WHOSE QUERY CLOSED UNDER IT IS NO FAULT: the session's own
      // teardown or replacement ended the query the read was asking, so
      // there is no level left to state (2026-11-18, a fault recorded as a
      // finished session closed).
      if (query !== active) {
        LOGGER.info({ cause: detail }, "the vendor query closed while its effort was being read; nothing is stated");
        return { kind: "failed", detail };
      }
      pushes.fault(sessionFault({ kind: "vendorQueryFailed" }, EFFORT_COMPONENT, `getSettings failed: ${detail}`));
      return { kind: "failed", detail };
    }
  }

  /** The last live-work level pushed, as its sorted handles joined; undefined before the first. */
  let lastLevelKey: string | undefined;

  /**
   * PUSH THE LIVE-WORK LEVEL when its membership changed (conversation.v1
   * SessionLiveWork): the whole set of announceable work the vendor process
   * holds running, by handle. Called after every fold that can change the
   * table and at every vendor-process end, so the daemon's ledger is exactly
   * the process's own statement and nothing read out of a record.
   */
  function pushLiveWorkLevel(why: string): void {
    const ids = live.workIds(levelEntries());
    const key = ids
      .map((id) => id.value)
      .sort()
      .join("\u0000");
    if (key === lastLevelKey) return;
    lastLevelKey = key;
    LOGGER.info({ named: ids.length, why }, "the live-work level changed and was pushed");
    pushes.push(
      create(conversationv1.SessionUpdateSchema, {
        update: { case: "liveWork", value: create(conversationv1.SessionLiveWorkSchema, { liveWork: ids }) },
      }),
    );
  }

  /**
   * THE WORK THE LEVEL NAMES: every announceable live item but a SHELL, whose
   * end has one writer (the sidecar's terminal, once the spool is read to its
   * end) and whose liveness is read from the record (conversation.v1
   * SessionLiveWork).
   */
  function levelEntries(): readonly LiveWorkEntry[] {
    return live.announceable().filter((entry) => taskKindOf(entry.taskType) !== "bash");
  }

  /** The SHELLS this process's own table holds running: the announceable work the level leaves out. */
  function tableShellEntries(): readonly LiveWorkEntry[] {
    return live.announceable().filter((entry) => taskKindOf(entry.taskType) === "bash");
  }

  /** The vendor process ended or was replaced: its work ends with it, and the level says so. */
  function endVendorProcessWork(why: string): void {
    live.clear(why);
    pushLiveWorkLevel(why);
    vendorBusy = false;
    refreshVendorActivity(why);
  }

  // -- the vendor's activity level (conversation.v1 SessionVendorActivity) ----

  /**
   * THE VENDOR'S OWN STATE, from its `session_state_changed` (emitted because
   * the vendor runs with CLAUDE_CODE_EMIT_SESSION_STATE_EVENTS, sdk/real-query.ts).
   * The vendor reports idle only when no turn runs or is queued, no background
   * task runs, no notification waits to be delivered and no wakeup or cron job
   * is pending, so it is busy across the span between a background task's end
   * and the first reply of the turn that hands its result back, which no turn
   * or live-work fact covers. A vendor process that has just started, and been
   * sent nothing, is idle.
   */
  let vendorBusy = false;
  /**
   * A RETRY IS OWED while the vendor-error retry chain stands
   * (engine/vendor-error-retry.ts): the failed turn is not done, it waits for
   * its retry (owner report, 2026-11-14: a turn failed on a network blip, the
   * session then read idle, a bounce registered at a deploy's handover took
   * the shim at that "freeness", and the retry the chain owed died with it).
   */
  let retryOwed = false;
  /** The activity last pushed, so an unchanged reading is not logged as a change. */
  let servedVendorBusyLast: boolean | undefined;

  /**
   * The vendor's activity AS ANY CONSUMER MAY SEE IT: busy, unless the only
   * thing it runs is the shim's own keep-alive. A keep-alive is never a turn in
   * flight to anyone outside this process (servedOpenTurn), and the vendor
   * running it is housekeeping no consumer waits on. Whatever the vendor still
   * owes once the keep-alive's slot closes reads busy again. A retry the
   * vendor-error retry chain owes reads busy too (retryOwed), so nothing that
   * waits for freeness -- a bounce, a stand-down -- takes the shim from under it.
   */
  function servedVendorBusy(): boolean {
    return (vendorBusy && open?.keepalive !== true) || retryOwed;
  }

  function vendorActivity(): conversationv1.SessionVendorActivity {
    return create(conversationv1.SessionVendorActivitySchema, {
      state: servedVendorBusy()
        ? { case: "busy", value: create(conversationv1.SessionVendorActivityBusySchema, {}) }
        : { case: "idle", value: create(conversationv1.SessionVendorActivityIdleSchema, {}) },
    });
  }

  /**
   * PUSH THE ACTIVITY LEVEL when the served reading changed: on the vendor's
   * own state change, when the keep-alive slot opens or closes around it, and
   * when the vendor process ends. The push table replays it to every watch
   * that opens later and drops an unchanged one.
   */
  function refreshVendorActivity(why: string): void {
    const busy = servedVendorBusy();
    if (busy === servedVendorBusyLast) return;
    servedVendorBusyLast = busy;
    LOGGER.info({ busy, vendor_busy: vendorBusy, why }, "the vendor's activity level changed and was pushed");
    pushes.push(create(conversationv1.SessionUpdateSchema, { update: { case: "vendorActivity", value: vendorActivity() } }));
  }

  /** Take the vendor's own state from its `session_state_changed`. */
  function noteVendorState(message: SdkMessage): void {
    if (message.type !== "system" || message.subtype !== "session_state_changed") return;
    const state = (message as { state?: unknown }).state;
    // ANY STATE BUT IDLE IS BUSY, an unrecognized one included: an unknown
    // state is never read as permission to stand the session down.
    vendorBusy = state !== "idle";
    LOGGER.debug({ state: String(state), vendor_busy: vendorBusy }, "the vendor stated its session state");
  }

  /** State the level in effect on WatchSession; the fan-out drops an unchanged one. */
  function pushEffortChanged(level: conversationv1.AgentEffortLevel): void {
    pushes.push(
      create(conversationv1.SessionUpdateSchema, {
        update: {
          case: "effortChanged",
          value: create(conversationv1.SessionEffortChangedSchema, { effectiveEffort: level }),
        },
      }),
    );
  }

  /**
   * Read the vendor's applied level and push it when it names one. NEVER
   * PUSHED while the vendor states no level: absence is "no level known".
   */
  async function pushAppliedEffort(): Promise<void> {
    const applied = await readAppliedEffort();
    if (applied.kind === "level") {
      pushEffortChanged(applied.level);
      return;
    }
    if (applied.kind === "none") LOGGER.debug({}, "the vendor states no effort level; nothing is pushed");
  }

  async function applyModel(model: conversationv1.AgentModel): Promise<void> {
    const active = query;
    if (active === undefined) return;
    const name = normalizeModel(model.name);
    await active.setModel(name === "" ? undefined : name);
    effectiveModel = name;
    pushModel();
    // A NEW MODEL CAN MOVE THE LEVEL: the vendor downgrades a level the model
    // lacks and sends none for a model that takes none.
    await pushAppliedEffort();
  }

  /**
   * Let the live query go: abort the SDK's controller, and fire the release
   * its message loop stops on. Every place the shim is done with a query
   * calls this, so the loop's end is the shim's own act.
   */
  function letQueryGo(): void {
    abort?.abort();
    release?.abort();
    release = undefined;
  }

  /**
   * Run the message loop of `active`, which ends when the vendor's stream
   * does or the moment `stop` (the query's release, see `letQueryGo`) fires.
   *
   * THE SHIM ENDS ITS OWN READ. Every place the shim lets a query go aborts
   * its controller and closes it, but a closed query is not a stream that
   * ends: nothing in the SDK's declared surface promises the iterator settles
   * after `close()`, and on 2026-10-25's deploy three stand-downs each waited
   * out the whole budget on a loop still parked in the vendor's iterator, at
   * ERROR. The wait on the vendor is raced against the release, so the loop
   * ends when the shim is done with the query, whatever the iterator does.
   * A message the vendor sends after the release is not read: the shim has let
   * the query go, and nothing it says can settle anything.
   */
  function runLoop(active: QueryLike, park: LoopPark, stop: AbortSignal): Promise<void> {
    const parkAt = (at: LoopPark["at"], message: string): void => {
      park.at = at;
      park.message = message;
      park.sinceMs = deps.nowMs();
    };
    return (async (): Promise<void> => {
      // WHERE A CLUMP OF VENDOR MESSAGES FORMED: each wait on the vendor for
      // the next message is timed, and a long one is recorded with how busy
      // this shim was across it (vendor-cadence.ts).
      const cadence = new VendorCadence(deps.nowMs);
      // THE VENDOR'S WORDS ALREADY SENT ARE STILL READ. Once the shim lets
      // the query go, each read gets one turn of the event loop to answer:
      // a message the SDK already holds (a refusal's error result, written
      // before the vendor exited) answers within it, and only a read that
      // would wait on the vendor ends the loop.
      let released = stop.aborted;
      const stopped = new Promise<typeof LOOP_STOPPED>((resolve) => {
        if (stop.aborted) resolve(LOOP_STOPPED);
        stop.addEventListener(
          "abort",
          () => {
            released = true;
            resolve(LOOP_STOPPED);
          },
          { once: true },
        );
      });
      const oneTurn = (): Promise<typeof LOOP_STOPPED> =>
        new Promise((resolve) => setImmediate(() => resolve(LOOP_STOPPED)));
      const messages = active[Symbol.asyncIterator]();
      try {
        for (;;) {
          // THE RACES SUBSCRIBE TO THE PENDING READ, so a vendor read that
          // rejects after the release won is a settled race's input, never an
          // unhandled rejection. A live read is one race and nothing more, so
          // the loop handles a message as soon after its arrival as it can.
          const pending = messages.next();
          let next = released ? LOOP_STOPPED : await Promise.race([pending, stopped]);
          if (next === LOOP_STOPPED) next = await Promise.race([pending, oneTurn()]);
          if (next === LOOP_STOPPED) {
            LOGGER.debug(
              { parked_ms: deps.nowMs() - park.sinceMs },
              "the shim let the query go; its message loop reads no more of it",
            );
            return;
          }
          if (next.done === true) break;
          const message = next.value;
          const barrier = barrierToken(message);
          if (barrier !== undefined) {
            detach.barrierRead(barrier);
            continue;
          }
          cadence.received();
          const named = messageKind(message);
          try {
            if (heldByRollbackBoot(active, message)) continue;
            parkAt("handling", named);
            await onSdkMessage(message);
            // THE BACKPRESSURE. The vendor stream is the one producer of rows
            // with no bound of its own, so while the store writer's backlog is
            // past its high-water mark the next message is not read. The writer
            // never evicts a row; this wait is what keeps its buffer bounded.
            parkAt("backpressure", named);
            await deps.persistence.whenWritable();
          } finally {
            parkAt("vendor", named);
            cadence.waiting();
          }
        }
        if (isStaleLoop(active)) return;
        if (endedRollbackBoot(active, "the restarted query's stream ended")) return;
        if (!standingDown) {
          // A QUERY THAT DIED BECAUSE ITS REWIND ANCHOR WAS REFUSED IS NOT A
          // LOST SESSION. The child exits 1 having said so on stderr; the
          // recovery reopens plainly and re-delivers the prompt.
          if (await recoverFromRewindRefusal("the vendor query ended without being asked to")) return;
          onQueryLost(
            create(conversationv1.SessionQueryDiedSchema, {
              cause: {
                case: "unexpectedEof",
                value: create(conversationv1.SessionQueryUnexpectedEofSchema, {}),
              },
            }),
            "the vendor query ended without being asked to",
          );
        }
      } catch (err) {
        if (isStaleLoop(active)) return;
        const cause = err instanceof Error ? err.message : String(err);
        if (endedRollbackBoot(active, cause)) return;
        // A QUERY THAT ENDS UNDER THE SESSION'S STAND-DOWN IS THE STAND-DOWN,
        // whichever way its stream ends: a clean end is already read so above,
        // and a failed read is the same end. An ordered SIGTERM reaches the
        // vendor child too (the daemon signals the shim's process group), so
        // the child exits 143 under the teardown, and that exit was recorded
        // as a lost query and a standing session fault (2026-11-28T01:39:15Z).
        if (standingDown) {
          LOGGER.info(
            { cause, ...vendorDeathFields() },
            "the vendor query ended under the session's stand-down; the end is the stand-down's, not a fault",
          );
          return;
        }
        if (await recoverFromRewindRefusal(cause)) return;
        onQueryLost(
          create(conversationv1.SessionQueryDiedSchema, {
            cause: {
              case: "iteratorFailure",
              value: create(conversationv1.SessionQueryIteratorFailureSchema, { cause }),
            },
          }),
          cause,
        );
      }
    })();
  }

  /**
   * Whether this loop belongs to a query the session has already let go.
   *
   * A REPLACED QUERY'S DEATH IS NOT THE LIVE QUERY'S DEATH. The keep-alive
   * rewind and the failed-start teardown both close the query they are done
   * with, and its loop then ends exactly as a real death does — so without this
   * a healthy session reported `query_died` and raised a permanent fault for a
   * query nothing was using. The live query is the only one that can lose the
   * session.
   */
  function isStaleLoop(active: QueryLike): boolean {
    if (query === active) return false;
    LOGGER.debug({}, "a query the session had already released ended its message loop");
    return true;
  }

  /**
   * The query is gone: report it, settle any pending start, unwedge the
   * callbacks.
   *
   * ONE DEATH, TWO STATEMENTS OF IT, ONE MESSAGE. `died` is pushed on
   * WatchSession AND carried by the open turn's terminal, so the two can
   * never disagree about the cause — and since they travel by independent
   * channels with no ordering between them, the terminal must say the death
   * itself rather than lean on the push arriving first.
   */
  function onQueryLost(died: conversationv1.SessionQueryDied, detail: string): void {
    LOGGER.error({ cause: detail, ...vendorDeathFields() }, "the vendor query is gone");
    standingDeath = died;
    pushes.push(
      create(conversationv1.SessionUpdateSchema, {
        update: { case: "queryDied", value: died },
      }),
    );
    // BEFORE ANYTHING ELSE. A start still waiting on `init` has its answer the
    // moment the query it was waiting on ends, and the teardown below would
    // otherwise run while the verb sat out the rest of its bound.
    settleStartOnQueryEnd(detail);
    peerAdmissions.abandonAll(detail);
    gate.standDown(`the vendor query died: ${detail}`, "abandoned");
    letRemotePromptsGo(`the vendor query died: ${detail}`);
    // NOTHING THE DEAD QUERY ANNOUNCED CAN SETTLE, so the fold lets go of it.
    deps.fold.endQuery(`the vendor query died: ${detail}`);
    query = undefined;
    endVendorProcessWork(`the vendor query died: ${detail}`);
    // THE STREAM OWNER GETS ITS OWN TERMINAL. `query_died` is a SESSION fact,
    // and a consumer watching the agent -- which is the consumer actually
    // waiting on the turn -- would otherwise see the stream simply stop
    // producing, with no terminal frame and no way to tell a dead query from a
    // slow one. Duplicated on purpose: a consumer with no stream open still
    // needs the session-level fact, and a consumer with no WatchSession open
    // still needs its turn concluded.
    writeQueryDeathTerminal(died, detail);
    setOpen(undefined);
    keepaliveScope.abandon(`the vendor query died: ${detail}`);
    cadence?.stop();
    networkResume.stop(`the vendor query died: ${detail}`);
    vendorErrorRetry.stop(`the vendor query died: ${detail}`);
    // NO RECOVERY PATH, DELIBERATELY. Nothing in this process restarts a query
    // it lost, so this fault is meant to stand for the session's life -- and it
    // holds its own component so a probe that still answers cannot clear it.
    pushes.fault(sessionFault({ kind: "vendorQueryFailed" }, VENDOR_QUERY_COMPONENT, detail));
  }

  // -- submission -----------------------------------------------------------

  /**
   * Deliver `said` as the send of `turn`, the turn now in the send slot.
   *
   * EVERY SEND IS STAMPED (ruled 2026-09-28). Its client uuid is minted here —
   * the keep-alive's was minted when its scope opened — and registered in the
   * send ledger before the push, so the vendor's echo of it is what attributes
   * the reply, never the order the reply arrives in.
   */
  async function submit(said: conversationv1.UserSaid, turn: OpenTurn, sentBy?: shimv1.StartTurnSentBy): Promise<void> {
    const content = saidContent(said);
    const uuid = turn.keepalive ? pendingKeepaliveUuid(turn) : promptUuid(turn.id.value);
    // AN AGENT'S PROMPT IS ANOTHER SESSION'S MESSAGE (engine/peer-send.ts).
    const peer = sentBy === undefined ? undefined : peerDeclarationOf(sentBy);
    // THE ROLLBACK PRECEDES A KEEP-ALIVE TOO, not only a real prompt. The anchor
    // never advances past the last real record, so the same obligation a real
    // prompt owes is owed by the next keep-alive beat, and discharging it here
    // keeps at most one keep-alive in the transcript (engine/keepalive.ts). The
    // real-prompt path is byte-for-byte the same rollback; nothing about it
    // changes.
    await yieldObligation(said, turn.keepalive, uuid, peer);
    const queue = prompts;
    if (queue === undefined) throw new Error("shim session: no query is accepting prompts");
    cadence?.pause();
    const admitted = pushPeerSend(queue, content, { uuid, turnId: turn.id.value, keepalive: turn.keepalive }, false, peer);
    LOGGER.debug(
      { keepalive: turn.keepalive, turn_id: turn.id.value, client_uuid: uuid, ...saidContentShape(content), peer: peer?.from ?? "" },
      "submitted a prompt to the vendor",
    );
    // A PEER SEND IS ACCEPTED ONCE THE VENDOR QUEUED IT, and a hold refuses
    // it here, which refuses the StartTurn (engine/turn.ts).
    await admitted;
  }

  /**
   * {@link pushSend} for a send that may be a peer message: its admission is
   * awaited from BEFORE the push, so no frame about it can go unheard, and
   * answered as a promise that settles when the vendor queued it (at once for
   * any other send). A push the queue refuses withdraws the wait.
   */
  function pushPeerSend(queue: PromptQueue, content: SaidContent, send: Send, join: boolean, peer: PeerDeclaration | undefined): Promise<void> {
    if (peer === undefined) {
      pushSend(queue, content, send, join);
      return Promise.resolve();
    }
    const admitted = peerAdmissions.expect(send.uuid, send.turnId, peer.from);
    try {
      pushSend(queue, content, { ...send, peer: true }, join, peer);
    } catch (err) {
      peerAdmissions.withdraw(send.uuid);
      throw err;
    }
    return admitted;
  }

  /** The keep-alive send's client uuid, minted when its scope opened. */
  function pendingKeepaliveUuid(turn: OpenTurn): string {
    const uuid = keepaliveScope.pendingUuid();
    if (uuid === undefined) {
      throw new Error(`shim session: keep-alive ${turn.id.value} is being submitted with no scope open`);
    }
    return uuid;
  }

  /**
   * Register a send and push it: THE ONE PATH a new send reaches the vendor by.
   * A push the queue refuses retires the send it had just registered, so the
   * ledger never holds open a send the vendor never received.
   */
  function pushSend(queue: PromptQueue, content: SaidContent, send: Send, join = false, peer?: PeerDeclaration): void {
    sends.sent(send);
    if (!send.keepalive) updateGaps.promptSent();
    // A JOIN rides the running turn's next request, so it starts no wait.
    if (!send.keepalive && !join) responseWait.promptSent(send.turnId);
    try {
      queue.push(userMessage(content, send.uuid, peer));
    } catch (err) {
      sends.forget(send.turnId, `the push was refused: ${err instanceof Error ? err.message : String(err)}`);
      throw err;
    }
    // THE SEND IS A RECORD IN THE REWIND'S SPAN: the vendor files it as a
    // `user` record under its client uuid. A JOIN is booked later, where the
    // vendor places it ({@link noteJoinFolded}, {@link openJoinAsOwnTurn}):
    // pushed into a running turn, it may land before or after that turn's
    // next anchor, and only the vendor's decision says which.
    if (!join) noteSendRecord(send.uuid, { turnId: send.turnId, keepalive: send.keepalive });
  }

  /**
   * One streaming-input send, carrying the client uuid the vendor echoes on
   * every reply to it (engine/sends.ts).
   *
   * A PEER SEND (an agent's prompt, engine/peer-send.ts) goes in the vendor's
   * cross-session envelope and carries the peer origin: the address it is
   * from, and the SENDER's own permission class when the daemon declared one.
   */
  function userMessage(content: SaidContent, clientUuid: string, peer?: PeerDeclaration): SdkUserMessage {
    // THE VENDOR ECHOES IT UNDER THIS UUID (`--replay-user-messages`), and the
    // echo is dropped by it (engine/replays.ts).
    ownSends.note(clientUuid);
    if (peer === undefined) {
      return {
        type: "user",
        message: { role: "user", content },
        parent_tool_use_id: null,
        uuid: clientUuid as SdkUserMessage["uuid"],
      };
    }
    return {
      type: "user",
      message: { role: "user", content: peerContent(content, peer) },
      parent_tool_use_id: null,
      uuid: clientUuid as SdkUserMessage["uuid"],
      origin: { kind: "peer", from: peer.from, ...(peer.fromMode === undefined ? {} : { fromMode: peer.fromMode }) },
    };
  }

  /**
   * THE SHARED COLLAPSE (ruled 2026-09-17).
   *
   * Both {@link yieldObligation} (run before every keep-alive and before every
   * real prompt) and {@link resetKeepalives} (the manual SIGUSR2 backdoor) roll
   * the vendor context back to the identical place: the last REAL assistant
   * record, discarding every keep-alive turn accumulated since. This is the ONE
   * place that performs that roll — replace the query with one that resumes
   * only THROUGH the anchor (`resumeSessionAt`), then settle the debt. The old
   * query is closed first: two queries on one conversation are two writers on
   * one transcript. Neither caller hand-edits or truncates the vendor's
   * transcript file; this is byte-for-byte the same declared `resumeSessionAt`
   * surface either way.
   *
   * A caller with a prompt riding on the collapse (`yieldObligation`) arranges
   * its own delivery and watch afterward; a caller with nothing to deliver
   * (`resetKeepalives`) just wants the collapse itself.
   */
  async function collapseToAnchor(
    owed: RewindObligation,
    current: SessionIdentity,
  ): Promise<{ ok: true } | { ok: false; detail: string }> {
    // A REWIND NEVER MEETS LIVE DETACHED WORK (engine/keepalive.ts): the
    // cadence sends no keep-alive while any is live, and a real turn rewinds
    // before it starts any, so live work here is a violated invariant. ERROR,
    // naming what the replaced query is about to kill; the rewind still runs,
    // because the prompt riding on it is owed a context without keep-alives.
    const doomed = live.all();
    if (doomed.length > 0) {
      LOGGER.error(
        {
          resume_session_at: owed.resumeSessionAt,
          anchor_turn_id: owed.anchorTurnId,
          discarded_keepalive_turns: owed.discardedKeepaliveTurns,
          detached_work: doomed.map(detachedWorkContext),
          detail: doomed
            .map((item) => `${item.taskType ?? "task"} ${item.toolUseId ?? item.taskId}: ${item.description}`)
            .join("; "),
        },
        "INVARIANT VIOLATED: a keep-alive rewind is about to replace the vendor query while detached work is live; the replaced process ends that work",
      );
    }
    try {
      await replaceQuery({
        binding: { kind: "resume", resumeSessionId: current.vendorSessionId },
        resumeSessionAt: owed.resumeSessionAt,
        keepsAnchor: true,
      });
    } catch (err) {
      return { ok: false, detail: err instanceof Error ? err.message : String(err) };
    }
    rewind.settled();
    return { ok: true };
  }

  /**
   * THE YIELD OBLIGATION.
   *
   * A real prompt must never build on keep-alive context, so when keep-alive
   * turns have run since the last real record the query is REPLACED by one that
   * resumes only THROUGH that record (`resumeSessionAt`), via the shared
   * {@link collapseToAnchor}.
   */
  async function yieldObligation(
    said: conversationv1.UserSaid,
    keepalive: boolean,
    clientUuid: string,
    peer?: PeerDeclaration,
  ): Promise<void> {
    const owed = rewind.obligation();
    if (owed === undefined) return;
    const current = identity;
    if (current === undefined) return;
    // INFO, WITH THE ANCHOR'S PROVENANCE. This is the one step that can lose a
    // real prompt, and when it goes wrong the only evidence anyone has is this
    // line naming which turn's assistant record the shim chose to resume at. The
    // two messages stay whole string literals (not one templated line) so the
    // log-classification guard can pin each at INFO by its exact text.
    const rewindContext = {
      resume_session_at: owed.resumeSessionAt,
      anchor_turn_id: owed.anchorTurnId,
      discarded_keepalive_turns: owed.discardedKeepaliveTurns,
      discarded_span: owed.span.map((turn) => ({ turn_id: turn.turnId, kind: turn.kind, uuids: [...turn.uuids] })),
      before: keepalive ? "keepalive" : "real_prompt",
    };
    if (keepalive) {
      LOGGER.info(
        rewindContext,
        "REWINDING the vendor context past the outstanding keep-alive turn before submitting the next keep-alive; at most one keep-alive is ever in the transcript",
      );
    } else {
      LOGGER.info(
        rewindContext,
        "REWINDING the vendor context past the trailing keep-alive turns before delivering a real prompt; the anchor is the assistant record of that turn",
      );
    }
    const collapsed = await collapseToAnchor(owed, current);
    if (!collapsed.ok) {
      // THE REWIND FAILED TO START. The prompt has not been queued yet, so the
      // recovery is simply a plain resume; `submit` pushes onto whatever query
      // this leaves behind.
      await abandonRewind(owed, current, collapsed.detail);
      return;
    }
    // WATCH IT LAND. The vendor may still refuse the anchor asynchronously, and
    // the prompt this rewind was performed FOR has to survive that.
    rewindWatch = {
      anchorUuid: owed.resumeSessionAt,
      anchorTurnId: owed.anchorTurnId,
      said,
      keepalive,
      clientUuid,
      peer,
    };
  }

  /**
   * THE MANUAL RESET (SIGUSR2 backdoor; ruled 2026-09-17).
   *
   * "Reset all the keep-alives to the last one": collapse every outstanding
   * keep-alive turn back to the last real record, through the exact same
   * {@link collapseToAnchor} the per-cycle rewind uses. Nothing is owed to a
   * prompt here — there is none in flight for this call — so on success there
   * is nothing further to watch. A no-op (no keep-alive debt, or no bound
   * session) is safe and logged as such.
   */
  async function resetKeepalives(): Promise<void> {
    const owed = rewind.obligation();
    if (owed === undefined) {
      LOGGER.info({}, "keep-alive reset requested: no keep-alive turns are outstanding; nothing to do");
      return;
    }
    const current = identity;
    if (current === undefined) {
      LOGGER.info({}, "keep-alive reset requested: no vendor session is bound; nothing to do");
      return;
    }
    LOGGER.info(
      {
        resume_session_at: owed.resumeSessionAt,
        anchor_turn_id: owed.anchorTurnId,
        discarded_keepalive_turns: owed.discardedKeepaliveTurns,
      },
      "RESETTING all outstanding keep-alive turns back to the last real record on request",
    );
    const collapsed = await collapseToAnchor(owed, current);
    if (!collapsed.ok) {
      await abandonRewind(owed, current, collapsed.detail);
      return;
    }
    LOGGER.info(
      { resume_session_at: owed.resumeSessionAt, anchor_turn_id: owed.anchorTurnId },
      "the keep-alive RESET landed: the vendor resumed at the last real record",
    );
  }

  /**
   * The rewind is off: forget the anchor, reopen plainly, and say so.
   *
   * Used by the synchronous failure (the replaced query never started) and by
   * the asynchronous one ({@link recoverFromRewindRefusal}). It never throws:
   * the caller is on a path whose whole purpose is that the session survives.
   */
  async function abandonRewind(
    owed: { resumeSessionAt: string; anchorTurnId: string },
    current: SessionIdentity,
    detail: string,
  ): Promise<boolean> {
    LOGGER.error(
      {
        resume_session_at: owed.resumeSessionAt,
        anchor_turn_id: owed.anchorTurnId,
        cause: detail,
        vendor_stderr: vendorStderrTail.trim(),
      },
      "the vendor REFUSED the keep-alive rewind's anchor; reopening the query WITHOUT a rewind so the prompt is delivered rather than lost",
    );
    rewind.clearAnchor("the vendor refused to resume at it");
    rewind.settled();
    if (!(await resumePlainly(current, "the refused rewind"))) return false;
    pushes.fault(
      sessionFault(
        { kind: "keepaliveFailed" },
        KEEPALIVE_REWIND_COMPONENT,
        `the vendor refused to resume at ${owed.resumeSessionAt}: ${detail}`,
      ),
    );
    return true;
  }

  /**
   * Reopen the query on a PLAIN resume of the same vendor session — no cut of
   * its own, only the live end every resume takes ({@link liveResumeAt}) —
   * after the vendor refused a truncating one: THE ONE RECOVERY shared by the
   * keep-alive rewind and RollBackSession. Answers whether the plain resume
   * started; it never throws, because the caller is on a path whose whole
   * purpose is that the session survives.
   */
  async function resumePlainly(current: SessionIdentity, replacing: string): Promise<boolean> {
    try {
      await replaceQuery({
        binding: { kind: "resume", resumeSessionId: current.vendorSessionId },
        ...resumeAtLiveEnd(current.vendorSessionId),
      });
      return true;
    } catch (err) {
      // The plain resume failed too. Nothing here can save the session, and
      // pretending otherwise would hide a dead query -- the caller's own loss
      // path takes it from here.
      LOGGER.error(
        { cause: err instanceof Error ? err.message : String(err) },
        "the plain resume that was to replace {replacing} ALSO failed; the session's own loss path owns this now", { replacing },
      );
      return false;
    }
  }

  /**
   * What the vendor said, when it is about the anchor this rewind named.
   *
   * Either the uuid itself appears in the words, or the vendor's own sentence
   * for the condition does. Both are checked because the sentence reaches us on
   * stderr and the uuid reaches us in an error result's `errors`.
   */
  function refusalNamesAnchor(words: string, anchorUuid: string): boolean {
    return vendorCutRefusal(`${words}\n${vendorStderrTail}`, anchorUuid) !== undefined;
  }

  /** An error result's words, or absence when the message is not one. */
  function resultErrorWords(message: SdkMessage): string | undefined {
    if (message.type !== "result" || message.subtype === "success") return undefined;
    const errors = (message as { errors?: unknown }).errors;
    const listed = Array.isArray(errors)
      ? errors.map((entry) => (typeof entry === "string" ? entry : JSON.stringify(entry))).join("; ")
      : "";
    return listed === "" ? message.subtype : `${message.subtype}: ${listed}`;
  }

  /**
   * Did this message settle the rewind the last real prompt rode in on?
   *
   * Answers TRUE only when the message was CONSUMED by a recovery: the query it
   * arrived on is closed, the prompt is re-delivered on its replacement, and
   * nothing downstream should see the refusal.
   */
  async function noteRewindOutcome(message: SdkMessage): Promise<boolean> {
    const watch = rewindWatch;
    if (watch === undefined) return false;
    if (message.type === "assistant" || (message.type === "result" && message.subtype === "success")) {
      rewindWatch = undefined;
      // Whole string literals, one per branch, so the log-classification guard
      // can pin each LANDED message at INFO by its exact text.
      const landedContext = {
        resume_session_at: watch.anchorUuid,
        anchor_turn_id: watch.anchorTurnId,
        before: watch.keepalive ? "keepalive" : "real_prompt",
      };
      if (watch.keepalive) {
        LOGGER.info(
          landedContext,
          "the keep-alive rewind LANDED: the vendor resumed at the anchor and is answering the next keep-alive",
        );
      } else {
        LOGGER.info(
          landedContext,
          "the keep-alive rewind LANDED: the vendor resumed at the anchor and is answering the real prompt",
        );
      }
      pushes.resolveComponent(KEEPALIVE_REWIND_COMPONENT, 0);
      return false;
    }
    const words = resultErrorWords(message);
    if (words === undefined) return false;
    return recoverFromRewindRefusal(words);
  }

  /**
   * The vendor refused the anchor after the prompt was already queued.
   *
   * THE PROMPT IS NEVER LOST. The query is reopened on a plain resume and the
   * same prompt delivered onto it; the session keeps its open turn, and the
   * footer gets a fault saying what happened.
   */
  async function recoverFromRewindRefusal(words: string): Promise<boolean> {
    const watch = rewindWatch;
    if (watch === undefined) return false;
    if (!refusalNamesAnchor(words, watch.anchorUuid)) return false;
    const current = identity;
    if (current === undefined) return false;
    rewindWatch = undefined;
    if (!(await abandonRewind({ resumeSessionAt: watch.anchorUuid, anchorTurnId: watch.anchorTurnId }, current, words))) {
      return false;
    }
    const queue = prompts;
    if (queue === undefined) {
      LOGGER.error(
        { resume_session_at: watch.anchorUuid, detail: "the plain resume produced no prompt queue" },
        "the plain resume left no prompt queue, so the prompt the refused rewind was carrying could not be re-delivered",
      );
      return false;
    }
    // THE SAME SEND, uuid and all: a re-delivered send is still that send,
    // still open in the ledger, and its answer must still be matched to it.
    queue.push(userMessage(saidContent(watch.said), watch.clientUuid, watch.peer));
    LOGGER.info(
      { resume_session_at: watch.anchorUuid, anchor_turn_id: watch.anchorTurnId },
      "the prompt the refused rewind was carrying was RE-DELIVERED on a plain resume; it was not lost",
    );
    return true;
  }

  // -- RollBackSession -------------------------------------------------------

  /**
   * ROLL THE CONVERSATION BACK to just before `to_before`'s prompt
   * (endpoint_roll_back_session.proto). The steps, in the contract's order:
   *
   *   1. plan the cut on the vendor transcript's chain (engine/rollback.ts);
   *   2. `restore_files`: ask the vendor, as a dry run, whether the files can
   *      go back — a no changes NOTHING, so it is asked before anything else;
   *   3. interrupt the open turn exactly as an unforced KillTurn does, and let
   *      its stop result reach the fold on the OLD query, so the daemon sees
   *      the normal interrupted terminal;
   *   4. `restore_files`: stop the dropped turns' detached work and restore the
   *      files, on the old query, before it closes;
   *   5. restart the query in place on the same vendor session, resumed at the
   *      fork point, and wait for its boot: the vendor judges the cut there.
   *      A prompt that opens the conversation has no fork point: the rollback
   *      empties the conversation, and the query restarts as a FRESH vendor
   *      session under a newly minted id, announced as a rotation once it
   *      booted (owner ruling, 2026-12-04).
   *
   * NOTHING IS RETRIED. A cut the vendor refuses leaves the conversation whole:
   * the session is resumed plainly and the refusal answered.
   */
  async function rollBackSession(request: shimv1.RollBackSessionRequest): Promise<shimv1.RollBackSessionResponse> {
    const context = {
      to_before: request.toBefore?.value ?? "",
      dropped_turns: request.droppedTurns.map((turn) => turn.value),
      files: request.files.case === "restoreFiles" ? "restore" : "keep",
    };
    const current = identity;
    if (!started || current === undefined || query === undefined) {
      LOGGER.info({ ...context, outcome: "no_session" }, "refused RollBackSession: no session is open");
      return rollBackSessionRefused({ kind: "noSession" }, "no session has been started on this shim");
    }
    if (rollingBack) {
      throw new Error("shim session: a RollBackSession arrived while another is still in progress");
    }
    rollingBack = true;
    let restarting = false;
    try {
      const answer = await rollBack(request, current, context, () => {
        restarting = true;
      });
      return answer;
    } finally {
      // A CUT THAT WAS MADE KEEPS THE ROLLBACK STANDING until its restart
      // settles (`settleRestart`); any other ending ends it here.
      if (!restarting) rollingBack = false;
    }
  }

  /**
   * The index of `vendorSessionId`'s transcript (engine/rollback.ts,
   * `createTranscriptIndex`). One is kept, for the conversation's current
   * transcript: a rotation to another vendor session starts a new one.
   */
  let transcriptIndex: TranscriptIndex | undefined;
  function transcriptIndexOf(vendorSessionId: string): TranscriptIndex {
    const file = transcriptPath(deps.env.configDir, deps.env.cwd, vendorSessionId);
    if (transcriptIndex?.file !== file) transcriptIndex = createTranscriptIndex(file);
    return transcriptIndex;
  }

  async function rollBack(
    request: shimv1.RollBackSessionRequest,
    current: SessionIdentity,
    context: { to_before: string; dropped_turns: string[]; files: string },
    restartBegins: () => void,
  ): Promise<shimv1.RollBackSessionResponse> {
    const restore = request.files.case === "restoreFiles";
    const prompt = promptUuid(context.to_before);
    let { plan, planned } = planRollBack(current, prompt, context, restore);
    // THE OPEN TURN'S PROMPT IS PLANNED ON A SETTLED TRANSCRIPT. A stop that
    // lands right after the prompt was delivered finds the vendor not yet
    // done taking it in, so its record may not be written. Stopping the
    // vendor settles it either way: the prompt is recorded, or the stop's
    // interrupt marker names it dropped (engine/rollback.ts, `promptPlace`).
    // The rollback drops the open turn, so stopping it is the rollback's own
    // first step, taken before the plan rather than after.
    if (plan.kind === "promptNotRecorded" && open !== undefined && !open.keepalive && open.id.value === context.to_before) {
      requireNothingInFlight();
      LOGGER.info(
        { ...planned, outcome: "prompt_not_recorded", detail: plan.detail },
        "the open turn's prompt is not recorded yet; stopping the vendor so the rollback is planned on its settled transcript",
      );
      await interruptForRollback();
      ({ plan, planned } = planRollBack(current, prompt, context, restore));
    }
    switch (plan.kind) {
      case "promptNotRecorded":
        LOGGER.info({ ...planned, outcome: "prompt_not_recorded", detail: plan.detail }, "refused RollBackSession: the prompt is not in the conversation");
        return rollBackSessionRefused({ kind: "promptNotRecorded" }, plan.detail);
      case "unseenPrompt":
        if (plan.why === "guardWouldRefuse") {
          LOGGER.info(
            { ...planned, outcome: "unseen_prompt", unseen_prompt_uuid: plan.vendorPromptUuid, why: plan.why },
            "refused RollBackSession: restoring files, a user message the vendor's guard would refuse sits after the cut; nothing was changed",
          );
          return rollBackSessionRefused(
            { kind: "unseenPrompt", vendorPromptUuid: plan.vendorPromptUuid },
            `the conversation after the cut holds user message ${plan.vendorPromptUuid}, which the vendor could refuse to drop after the files were restored`,
          );
        }
        LOGGER.info(
          { ...planned, outcome: "unseen_prompt", unseen_prompt_uuid: plan.vendorPromptUuid, why: plan.why },
          "refused RollBackSession: a prompt the caller did not name sits after the cut",
        );
        return rollBackSessionRefused(
          { kind: "unseenPrompt", vendorPromptUuid: plan.vendorPromptUuid },
          `the conversation after the cut holds prompt ${plan.vendorPromptUuid}, which no dropped turn names`,
        );
      case "cut":
        break;
    }
    const cut = { ...planned, fork_point: plan.forkPoint ?? "", empties: plan.forkPoint === undefined, prompt_place: plan.place };
    requireNothingInFlight();
    // A DROPPED PROMPT RESTORES NO FILES: the plan allows it only with nothing
    // after its marker, so nothing changed the files since it was sent, and
    // the vendor holds no checkpoint for a prompt it never took in.
    const rewinds = restore && plan.place === "recorded";
    const before = requireQuery();
    if (rewinds) {
      const dry = await before.rewindFiles(plan.promptUuid, { dryRun: true });
      if (!dry.canRewind) {
        const vendorMessage = dry.error ?? "";
        LOGGER.info(
          { ...cut, outcome: "files_not_restorable", vendor_message: vendorMessage, dry_run: true },
          "refused RollBackSession: the vendor cannot restore the files to the prompt; nothing was changed",
        );
        return rollBackSessionRefused(
          { kind: "filesNotRestorable", vendorMessage },
          `the vendor cannot restore the files to prompt ${plan.promptUuid}: ${vendorMessage}`,
        );
      }
    }
    LOGGER.info(cut, "ROLLING BACK the vendor conversation to just before the prompt");
    await interruptForRollback();
    let restored: readonly string[] | undefined;
    if (restore) await turns.stopWorkSpawnedBy(context.dropped_turns);
    if (restore && !rewinds) {
      restored = [];
      LOGGER.info(cut, "restored no files: the vendor dropped the prompt, and nothing after it changed them");
    }
    if (rewinds) {
      const done = await requireQuery().rewindFiles(plan.promptUuid);
      if (!done.canRewind) {
        const vendorMessage = done.error ?? "";
        LOGGER.error(
          { ...cut, outcome: "files_not_restorable", detail: vendorMessage, dry_run: false },
          "the vendor refused to restore the files after its dry run allowed it; the conversation is left whole",
        );
        return rollBackSessionRefused(
          { kind: "filesNotRestorable", vendorMessage },
          `the vendor refused to restore the files to prompt ${plan.promptUuid} after its dry run allowed it: ${vendorMessage}`,
        );
      }
      restored = done.filesChanged ?? [];
      LOGGER.info({ ...cut, restored_paths: restored }, "restored the files to the prompt");
    }
    // THE GUARD VALIDATES ONE DROPPED TURN ONLY (sdk.d.ts, `resumeDropsTurn`),
    // and refuses the shim's own keep-alives too, so the plan arms it only
    // where it would let every entry past the fork point go; otherwise the
    // plan's own check stands in.
    const dropsTurn = armedGuard(plan.guard, cut);
    // THE ANSWER GOES NOW, THE RESTART BEHIND IT. Everything the shim can know
    // before the vendor boots is known: the cut is planned, the turn stopped,
    // the files restored. The vendor judges the cut at its boot, and says how
    // on SessionRollbackSettled.
    restartBegins();
    const settling = settleRestart(current, plan.forkPoint, dropsTurn, cut, context.dropped_turns, restored).finally(() => {
      if (restartSettling === settling) restartSettling = undefined;
    });
    restartSettling = settling;
    LOGGER.info(
      { ...cut, resume_drops_turn: dropsTurn ?? "", restored_paths: restored ?? [] },
      plan.forkPoint === undefined
        ? "CUT MADE: the rollback is answered; the conversation is emptied, and the vendor restarts as a fresh session behind the answer"
        : "CUT MADE: the rollback is answered; the vendor restarts at the fork point behind the answer",
    );
    return rollBackSessionSucceeded(restored);
  }

  /**
   * Plan the rollback before PROMPT on the transcript as it stands now, with
   * the context every outcome is logged with.
   */
  function planRollBack(
    current: SessionIdentity,
    prompt: string,
    context: { to_before: string; dropped_turns: string[]; files: string },
    restore: boolean,
  ): { plan: CutPlan; planned: Record<string, unknown> } {
    const index = transcriptIndexOf(current.vendorSessionId);
    const file = index.file;
    const read = readLiveChain(index, rolledBackPromptUuids());
    if (read.kind === "unreadable") {
      throw new Error(`shim session: the vendor transcript ${file} could not be read to plan the rollback: ${read.detail}`);
    }
    const plan: CutPlan =
      read.kind === "no_transcript"
        ? { kind: "promptNotRecorded", detail: `no vendor transcript exists at ${file}` }
        : planCut(read.transcript, prompt, context.dropped_turns.map((turn) => promptUuid(turn)), restore ? "restore" : "keep");
    const head = read.kind === "ok" && read.end.kind === "cut" ? read.end.forkPoint : "";
    return { plan, planned: { ...context, vendor_prompt_uuid: prompt, chain_head: head } };
  }

  /**
   * NOTHING THE ROLLBACK MUST NOT INTERRUPT. A start still being processed or
   * a prompt waiting to join the running turn would be sent onto the query
   * the rollback replaces, and lost with it.
   */
  function requireNothingInFlight(): void {
    if (turns.startInFlight()) {
      throw new Error("shim session: RollBackSession arrived while a StartTurn is being processed");
    }
    if (joins.length > 0) {
      throw new Error(`shim session: RollBackSession arrived while turn ${joins[0]?.turn.id.value ?? ""} waits to join the running turn`);
    }
  }

  /**
   * Restart the vendor at the fork point behind a rollback's answer, and state
   * how it settled (SessionRollbackSettled). NEVER REJECTS: every call that
   * needs the vendor waits on it (`restartSettling`), so every ending is caught,
   * recorded and stated here.
   *
   * NO FORK POINT EMPTIES THE CONVERSATION. The vendor restarts as a fresh
   * session under a newly minted id, and the session rotates to that id only
   * once it booted, exactly as the cold gate's clear binds one: the AgentId,
   * and so the book the feed reads, does not move. A boot that fails leaves
   * the identity on the old id, which the whole resume after it reopens.
   */
  async function settleRestart(
    current: SessionIdentity,
    forkPoint: string | undefined,
    dropsTurn: string | undefined,
    cut: Record<string, unknown>,
    droppedTurns: readonly string[],
    restored: readonly string[] | undefined,
  ): Promise<void> {
    let outcome: conversationv1.SessionRollbackSettled["outcome"];
    const restartAt: { binding: VendorBinding; resumeSessionAt?: string } =
      forkPoint === undefined
        ? { binding: { kind: "fresh", sessionId: mintSessionId() } }
        : { binding: { kind: "resume", resumeSessionId: current.vendorSessionId }, resumeSessionAt: forkPoint };
    const fresh = restartAt.binding.kind === "fresh" ? restartAt.binding.sessionId : undefined;
    try {
      const boot = await restartAtFork(restartAt, dropsTurn);
      switch (boot.kind) {
        case "booted":
          // THE KEEP-ALIVE STATE STARTS OVER: its anchor and every keep-alive
          // turn it owed lie past the fork point, in the branch just dropped.
          rewind.clearAnchor("the conversation was rolled back past it");
          rewind.settled();
          rewindWatch = undefined;
          for (const turn of droppedTurns) rolledBackTurns.add(turn);
          if (fresh !== undefined) await rotate(fresh);
          LOGGER.info(
            { ...cut, resume_drops_turn: dropsTurn ?? "", outcome: "success", restored_paths: restored ?? [], vendor_session_id: fresh ?? current.vendorSessionId },
            fresh === undefined
              ? "ROLLED BACK: the vendor resumed the conversation at the fork point"
              : "ROLLED BACK: the conversation is empty, and the vendor runs it as a fresh session",
          );
          outcome = { case: "resumedAtCut", value: create(conversationv1.SessionRollbackResumedAtCutSchema, {}) };
          break;
        case "refused":
          LOGGER.error(
            { ...cut, resume_drops_turn: dropsTurn ?? "", outcome: "vendor_refused", detail: boot.vendorMessage },
            "the vendor REFUSED the rollback's cut at resume; resuming the session whole, without retrying",
          );
          outcome = {
            case: "refused",
            value: create(conversationv1.SessionRollbackRefusedSchema, { vendorMessage: boot.vendorMessage }),
          };
          await resumeWholeAfterRollback(current, boot.vendorMessage);
          break;
        case "failed":
          LOGGER.error(
            { ...cut, outcome: "failed", detail: boot.detail },
            "the rollback's restarted query did not boot; resuming the session whole",
          );
          outcome = { case: "failed", value: create(conversationv1.SessionRollbackFailedSchema, { detail: boot.detail }) };
          await resumeWholeAfterRollback(current, boot.detail);
          break;
      }
    } catch (err) {
      // THE WHOLE RESUME FAILED TOO: the session's query is lost, which
      // `resumeWholeAfterRollback` has already stated as its death.
      const detail = err instanceof Error ? err.message : String(err);
      LOGGER.error({ ...cut, outcome: "failed", detail }, "the rollback's restart could not settle the session");
      outcome = { case: "failed", value: create(conversationv1.SessionRollbackFailedSchema, { detail }) };
    } finally {
      rollingBack = false;
    }
    const settled = create(conversationv1.SessionRollbackSettledSchema, {
      droppedTurns: droppedTurns.map((value) => create(conversationv1.TurnIdSchema, { value })),
      outcome,
    });
    lastRollbackSettled = settled;
    pushes.push(create(conversationv1.SessionUpdateSchema, { update: { case: "rollbackSettled", value: settled } }));
  }

  /**
   * FN, run once any rollback's restart has settled (`restartSettling`).
   *
   * WITH NO RESTART UNDER WAY FN RUNS AT ONCE, in the caller's own turn:
   * StartTurn registers its start synchronously, and a keep-alive that fires
   * between the call and an await here would beat while a start is in flight.
   */
  function afterRestart<A extends unknown[], R>(fn: (...args: A) => R | Promise<R>, name: string = fn.name): (...args: A) => Promise<R> {
    return (...args: A) => {
      const settling = restartSettling;
      if (settling === undefined) return admitted(name, () => fn(...args));
      return settling.then(() => admitted(name, () => fn(...args)));
    };
  }

  /**
   * CALL, run as the verb NAME of a session this shim holds: at once, or once a
   * detach under way has settled (engine/detach.ts). It is counted while it
   * runs, so no detach copies the session's state from under it.
   */
  function admitted<R>(name: string, call: () => R | Promise<R>): Promise<R> {
    const served = detach.served;
    if (served !== undefined) return served.then(() => admitted(name, call));
    const key = Symbol(name);
    verbsRunning.set(key, name);
    // SYNCHRONOUS UP TO CALL'S OWN FIRST AWAIT, as afterRestart's callers need.
    const running = (async (): Promise<R> => call())();
    return running.finally(() => verbsRunning.delete(key));
  }

  /** The prompt uuid the guard is armed with, or absence, logging why it is not armed. */
  function armedGuard(guard: GuardArming, cut: Record<string, unknown>): string | undefined {
    switch (guard.kind) {
      case "armed":
        return guard.resumeDropsTurn;
      case "severalTurns":
        LOGGER.debug({ ...cut, guard: "several_turns" }, "the vendor's guard is not armed: the rollback drops several turns");
        return undefined;
      case "unattributable":
        LOGGER.info(
          { ...cut, guard: "unattributable", record_uuid: guard.recordUuid },
          "the vendor's guard is not armed: an entry past the fork point it would refuse is one the shim knows",
        );
        return undefined;
      case "promptDropped":
        LOGGER.info(
          { ...cut, guard: "prompt_dropped" },
          "the vendor's guard is not armed: the vendor dropped the prompt unrecorded, so no record names the turn",
        );
        return undefined;
      case "emptied":
        LOGGER.debug({ ...cut, guard: "emptied" }, "the vendor's guard is not armed: the conversation is emptied, so nothing is resumed");
        return undefined;
    }
  }

  /** The derived prompt uuids of every rolled-back turn. */
  function rolledBackPromptUuids(): ReadonlySet<string> {
    return new Set([...rolledBackTurns].map((turn) => promptUuid(turn)));
  }

  /**
   * The rolled-back prompt that opens `vendorSessionId`'s transcript, when a
   * rollback emptied that conversation, or absence when it holds anything
   * live (engine/rollback.ts, `liveEnd`). A transcript whose chain cannot be
   * read is no answer here: the resume reads it again (`resumeAtLiveEnd`)
   * inside the start's own failure path, which refuses the start with it.
   */
  function rolledBackToEmpty(vendorSessionId: string): string | undefined {
    if (rolledBackTurns.size === 0) return undefined;
    const index = transcriptIndexOf(vendorSessionId);
    const read = readLiveChain(index, rolledBackPromptUuids());
    switch (read.kind) {
      case "unreadable":
      case "no_transcript":
        return undefined;
      case "ok":
        return read.end.kind === "empty" ? read.end.promptUuid : undefined;
    }
  }

  /**
   * Where a resume of `vendorSessionId` starts: the conversation's live end
   * (engine/rollback.ts, `readLiveChain`) as `resumeSessionAt`, or nothing for
   * the newest record. NEVER `resumeDropsTurn`: the dropped turns' entries
   * were judged when they were rolled back. A transcript whose live end cannot
   * be read fails the resume loudly rather than bring dropped turns back.
   *
   * A CONVERSATION ROLLED BACK TO EMPTY IS NEVER RESUMED: it runs on a fresh
   * vendor session (`settleRestart`), and a start finds it empty before it
   * would resume (`rolledBackToEmpty`). Asked to resume one, this throws.
   */
  function resumeAtLiveEnd(vendorSessionId: string): { resumeSessionAt?: string } {
    if (rolledBackTurns.size === 0) return {};
    const index = transcriptIndexOf(vendorSessionId);
    const file = index.file;
    const read = readLiveChain(index, rolledBackPromptUuids());
    const context = { vendor_session_id: vendorSessionId, rolled_back_turns: [...rolledBackTurns] };
    switch (read.kind) {
      case "unreadable":
        // Recorded at ERROR where it was found (engine/rollback.ts); raised here.
        throw new Error(`shim session: the vendor transcript ${file} could not be read to resume it: ${read.detail}`);
      case "no_transcript":
        LOGGER.debug(context, "resuming whole: the vendor has written no transcript to end before a rolled-back turn");
        return {};
      case "ok":
        if (read.end.kind === "empty") {
          throw new Error(
            `shim session: vendor session ${vendorSessionId} was rolled back to empty (prompt ${read.end.promptUuid} opens it) and is never resumed`,
          );
        }
        if (read.end.kind !== "cut") {
          LOGGER.debug(context, "resuming whole: no rolled-back turn's prompt is on the conversation's chain");
          return {};
        }
        LOGGER.info(
          { ...context, prompt_uuid: read.end.promptUuid, resume_session_at: read.end.forkPoint },
          "resuming at the cut: the transcript's tail still holds a rolled-back turn",
        );
        return { resumeSessionAt: read.end.forkPoint };
    }
  }

  /** The live query, which a rollback step needs; its absence is the session lost mid-rollback. */
  function requireQuery(): QueryLike {
    const active = query;
    if (active === undefined) throw new Error("shim session: the vendor query is gone; the rollback cannot go on");
    return active;
  }

  /**
   * Step 3: interrupt whatever a consumer could address — the send slot's real
   * turn and a vendor-started one beside it — through KillTurn's own interrupt,
   * waiting each time for the stopped turn's result to be folded. The shim's
   * own keep-alive is housekeeping and is let go rather than interrupted: the
   * restart discards everything it sent.
   */
  async function interruptForRollback(): Promise<void> {
    for (;;) {
      const interrupted = await turns.interruptForRollback();
      if (interrupted === undefined) break;
      await awaitStopResult(interrupted);
    }
    const beat = open;
    if (beat?.keepalive === true) {
      releaseTurn(beat);
      keepaliveScope.abandon("a rollback replaced the query the keep-alive was sent on");
      LOGGER.info({ keepalive_turn: beat.id.value }, "let the keep-alive go: the rollback discards everything it sent");
    }
  }

  /**
   * Wait for the interrupted turn's terminal to be written — the held stop
   * command retires on it — by the vendor's own stop result or, once
   * {@link STOP_RESULT_BOUND_MS} runs out, by the shim ({@link armStopBound}):
   * the one bounded wait every stop takes.
   */
  async function awaitStopResult(interrupted: OpenTurn): Promise<void> {
    if (stopCommand === undefined) return;
    armStopBound(interrupted.id);
    stopRetired ??= settleable();
    await stopRetired.promise;
  }

  /**
   * Step 5: restart the query in place — the one restart, {@link replaceQuery}
   * — bound as `at` says (resumed at the fork point, or fresh for a
   * conversation the rollback emptied), and judge its boot.
   *
   * HOW THE BOOT IS AWAITED. The CLI loads the conversation (where the
   * `resumeDropsTurn` guard runs) during its headless boot, BEFORE its input
   * loop starts, and its input loop is what answers control requests; a refused
   * boot writes its error result, says it on stderr, and exits 1 (verified in
   * the 0.3.280 binary's boot path and the sdk.d.ts contract). So the same
   * control round-trip StartSession settles on, `supportedModels()`, answering
   * within its bound PROVES the cut was taken, and its failure is followed by
   * the query's end: the refusal is then read off the error result held while
   * booting, the stream's end, and the child's stderr.
   */
  async function restartAtFork(
    at: { binding: VendorBinding; resumeSessionAt?: string },
    dropsTurn: string | undefined,
  ): Promise<BootOutcome> {
    const boot: RollbackBoot = { query: undefined, refusal: undefined, ended: settleable<string>() };
    rollbackBoot = boot;
    // THE NEW CHILD'S OWN WORDS ONLY: a refusal the old child printed must not
    // read as this one's.
    vendorStderrTail = "";
    try {
      try {
        await replaceQuery({
          binding: at.binding,
          ...(at.resumeSessionAt === undefined ? {} : { resumeSessionAt: at.resumeSessionAt }),
          ...(dropsTurn === undefined ? {} : { resumeDropsTurn: dropsTurn }),
          beforeLoop: (created) => {
            boot.query = created;
          },
        });
      } catch (err) {
        const detail = err instanceof Error ? err.message : String(err);
        const refusal = vendorCutRefusal(`${detail}\n${vendorStderrTail}`);
        return refusal === undefined
          ? { kind: "failed", detail: `the restarted query could not be created: ${detail}` }
          : { kind: "refused", vendorMessage: refusal };
      }
      return await judgeBoot(boot);
    } finally {
      rollbackBoot = undefined;
    }
  }

  /** The boot's verdict; see {@link restartAtFork} for how it is read. */
  async function judgeBoot(boot: RollbackBoot): Promise<BootOutcome> {
    const active = boot.query;
    if (active === undefined) throw new Error("shim session: the restarted query was never bound to its boot");
    const boundMs = deps.liveSignalTimeoutMs ?? LIVE_SIGNAL_TIMEOUT_MS;
    try {
      await withinBound(active.supportedModels(), boundMs, "supportedModels");
      return { kind: "booted" };
    } catch (err) {
      const answer = err instanceof Error ? err.message : String(err);
      let how: string;
      try {
        how = await withinBound(boot.ended.promise, boundMs, "the end of the query whose boot did not answer");
      } catch (endErr) {
        how = endErr instanceof Error ? endErr.message : String(endErr);
      }
      const refusal = vendorCutRefusal([boot.refusal ?? "", how, answer, vendorStderrTail].join("\n"));
      if (refusal !== undefined) return { kind: "refused", vendorMessage: refusal };
      return { kind: "failed", detail: `${answer}; ${how}; vendor stderr: ${vendorStderrTail.trim()}` };
    }
  }

  /**
   * The cut is off: reopen the session plainly, through the one recovery the
   * keep-alive rewind's refusal uses ({@link resumePlainly}). A plain resume
   * that ALSO fails has lost the session, which is the loss path's to report.
   */
  async function resumeWholeAfterRollback(current: SessionIdentity, why: string): Promise<void> {
    if (await resumePlainly(current, "the refused rollback")) return;
    const detail = `the rollback's cut failed (${why}) and the plain resume after it failed too`;
    onQueryLost(
      create(conversationv1.SessionQueryDiedSchema, {
        cause: { case: "iteratorFailure", value: create(conversationv1.SessionQueryIteratorFailureSchema, { cause: detail }) },
      }),
      detail,
    );
    throw new Error(`shim session: ${detail}`);
  }

  /** The restarted query's boot holds an error result rather than folding it. */
  function heldByRollbackBoot(active: QueryLike, message: SdkMessage): boolean {
    const boot = rollbackBoot;
    if (boot === undefined || boot.query !== active) return false;
    const words = resultErrorWords(message);
    if (words === undefined) return false;
    boot.refusal = words;
    LOGGER.info({ detail: words }, "the restarted query answered its boot with an error result; the rollback judges it");
    return true;
  }

  /** The restarted query's end, while its boot is judged, is the rollback's. */
  function endedRollbackBoot(active: QueryLike, how: string): boolean {
    const boot = rollbackBoot;
    if (boot === undefined || boot.query !== active) return false;
    LOGGER.info({ detail: how }, "the restarted query ended while its boot was being judged; the rollback judges it");
    boot.ended.resolve(how);
    return true;
  }

  /**
   * A boundary the anchor cannot be trusted across.
   *
   * The vendor's own compaction and its conversation reset both move the file
   * the uuid names out from under it, and neither replaces the query -- so
   * neither is caught by {@link startQuery}'s clear.
   */
  function noteRewindBoundary(message: SdkMessage): void {
    if (message.type === "conversation_reset") {
      rewind.clearAnchor("the vendor reset the conversation");
      rewindWatch = undefined;
      return;
    }
    if (message.type !== "system" || message.subtype !== "compact_boundary") return;
    rewind.clearAnchor("the vendor compacted the conversation");
    rewindWatch = undefined;
  }

  async function replaceQuery(options: {
    binding: QuerySpec["binding"];
    resumeSessionAt?: string;
    resumeDropsTurn?: string;
    /** The keep-alive rewind itself, which resumes THROUGH the anchor it keeps. */
    keepsAnchor?: boolean;
    /** Run on the new query before its message loop reads anything. */
    beforeLoop?: (created: QueryLike) => void;
  }): Promise<QueryLike> {
    const previous = query;
    const previousPrompts = prompts;
    query = undefined;
    prompts = undefined;
    // THE PREVIOUS VENDOR PROCESS ENDS HERE, and nothing it ran outlives it:
    // the next process states its own level from empty.
    if (previous !== undefined) endVendorProcessWork("the vendor query was replaced by a new one");
    letQueryGo();
    previousPrompts?.close();
    if (previous !== undefined) closeQuery(previous);
    // THE REPLACED QUERY ANSWERS NOTHING MORE, so nothing it announced can
    // settle; the fold lets go of it before the new query's first message.
    deps.fold.endQuery("the query was replaced");
    // AN ASK IT WITHDREW CAN NO LONGER BE TOLD APART (Remote Control): the
    // query whose next word would have said how it ended is gone.
    gate.settleWithdrawn("the vendor query was replaced", "abandoned");
    letRemotePromptsGo("the vendor query was replaced");
    // THE OLD CHILD'S LAST WRITES LAND BEFORE THE NEW CHILD READS: its exit
    // re-appends the checkpoint the new child's loader starts from
    // (VENDOR_EXIT_BOUND_MS).
    if (previous !== undefined) await awaitChildExit(previous);
    return startQuery(options.binding, options);
  }

  async function startQuery(
    binding: QuerySpec["binding"],
    options: {
      resumeSessionAt?: string;
      resumeDropsTurn?: string;
      keepsAnchor?: boolean;
      beforeLoop?: (created: QueryLike) => void;
      /** Take over this running child instead of starting one: the vendor is where it was, so nothing it holds is reset. */
      attach?: HeldChildCut;
    } = {},
  ): Promise<QueryLike> {
    const { resumeSessionAt, resumeDropsTurn, beforeLoop, attach } = options;
    // EVERY QUERY BINDING THAT IS NOT ITSELF THE REWIND DROPS THE ANCHOR. A
    // session's opening, a cold-gate answer, a rotation, a restart, a
    // rollback's cut and a plain replacement all put the vendor somewhere the
    // remembered uuid may not exist; carrying it across one is how a dead uuid
    // reaches `resumeSessionAt`.
    if (options.keepsAnchor !== true && attach === undefined) {
      rewind.clearAnchor("the query was replaced without a rewind");
      rewindWatch = undefined;
    }
    const queue = new PromptQueue();
    const controller = new AbortController();
    const sessionKind = sessionProfile().kind;
    const child: VendorChild = { spawned: false, ended: settleable<VendorEnd>() };
    const created = await openQuery({
      profile: sessionProfile(),
      // EVERY AGENT SESSION'S QUERY ECHOES ITS USER MESSAGES, so Remote
      // Control can be turned on without a new vendor process
      // (engine/replays.ts).
      ...(sessionKind === "agent" ? { replayUserMessages: true } : {}),
      binding,
      workspaceName: requireWorkspaceName(),
      permissionMode: toVendorPermissionMode(permissionMode),
      canUseTool: gate.canUseTool,
      abortController: controller,
      prompt: queue,
      onStderr: noteVendorStderr,
      onChildSpawn: () => {
        child.spawned = true;
      },
      onChildExit: (exit) => {
        noteVendorExit(exit);
        if (child.held !== undefined) childRecord.forget(child.held.ref);
        child.ended.resolve(exit);
      },
      ...(deps.holdVendorChild !== undefined
        ? {
            heldChild: {
              source: attach === undefined ? { kind: "spawn", place: deps.holdVendorChild, record: childRecord.keep } : { kind: "attach", cut: attach },
              onHeld: (held) => {
                child.held = held;
              },
            },
          }
        : {}),
      ...(effectiveModel === "" ? {} : { model: effectiveModel }),
      ...(resumeSessionAt === undefined ? {} : { resumeSessionAt }),
      ...(resumeDropsTurn === undefined ? {} : { resumeDropsTurn }),
    });
    childOf.set(created, child);
    query = created;
    prompts = queue;
    abort = controller;
    const released = new AbortController();
    release = released;
    // A NEW QUERY RUNS NO VENDOR TURN YET: whatever the last one was midway
    // through ended with it.
    if (attach === undefined) keepaliveScope.queryBound();
    // BEFORE THE LOOP READS ANYTHING: the stop a rewind causes may be the new
    // query's first word.
    if (options.keepsAnchor === true) keepaliveScope.rewound();
    beforeLoop?.(created);
    const park: LoopPark = { at: "vendor", message: "", sinceMs: deps.nowMs() };
    loopPark = park;
    loop = runLoop(created, park, released.signal);
    // THE BRIDGE IN FORCE IS PUT BACK ON EVERY NEW VENDOR PROCESS, re-binding
    // the same claude.ai session (engine/remote-control.ts). Not awaited: the
    // bridge is the vendor's own connection, and nothing the query does next
    // waits on it.
    if (remoteControl.enabled && attach === undefined) {
      inBackground("Remote Control's put-back", reapplyRemoteControl(created, "a new vendor process"));
    }
    return created;
  }

  /** Put the held bridge back in force on `created`, the query just opened. */
  async function reapplyRemoteControl(created: QueryLike, why: string): Promise<void> {
    const outcome = await remoteControl.reapply(created, why, () => query === created);
    if (outcome === undefined) return;
    if (outcome.kind === "refused") {
      // NOT STANDING NOW IS NOT A FAULT: a query let go while the call ran
      // (a refused rollback boot) is replaced by one that is owed it too.
      if (query !== created) return;
      if (await networkRefusedBridge(outcome.detail)) {
        if (query !== created) return;
        bridgeOwedToNetwork = created;
        // INFO: the network fault already states the outage, and its
        // resolution answers this.
        LOGGER.info(
          { why, cause: outcome.detail, bridge_session_id: remoteControl.bridgeSessionId ?? "" },
          "the vendor could not put the Remote Control bridge back while the API is unreachable; it is asked again once the network is restored",
        );
        return;
      }
      if (query !== created) return;
      LOGGER.error(
        { cause: outcome.detail, bridge_session_id: remoteControl.bridgeSessionId ?? "" },
        "the Remote Control bridge could not be put back on the new vendor process; claude.ai cannot reach the session",
      );
      pushes.fault(sessionFault({ kind: "vendorQueryFailed" }, REMOTE_CONTROL_COMPONENT, outcome.detail));
      return;
    }
    pushes.resolveComponent(REMOTE_CONTROL_COMPONENT, 0);
  }

  /**
   * Whether the vendor's refusal of a put-back was the network's: the
   * session's network fault stands, or a probe now cannot reach the API,
   * which then stands the fault.
   *
   * A BRIDGE THE NETWORK REFUSED IS OWED, NEVER DROPPED (2026-12-06 11:34,
   * main (doom)): a keep-alive rewind opened a new vendor process while DNS was
   * down, the vendor answered "Couldn't reconnect to your Remote Control
   * session" three seconds after the fault stood, and nothing asked for the
   * bridge again once the network returned at 21:25. The vendor's words name
   * no network, so the shim's own view of the network decides, and the probe
   * makes the verdict independent of whether the fault or the refusal was
   * seen first.
   */
  async function networkRefusedBridge(detail: string): Promise<boolean> {
    if (networkResume.faultStands()) return true;
    let answer: ProbeAnswer;
    try {
      answer = await deps.probeApiReachable();
    } catch (err) {
      // A PROBE IS NOT SUPPOSED TO THROW: an unreachable API is its answer.
      const cause = err instanceof Error ? err.message : String(err);
      LOGGER.error({ cause, refusal: detail }, "the reachability probe threw instead of answering whether the network refused the bridge");
      return false;
    }
    if (answer.reachable) return false;
    noteNetworkReach({ kind: "unreachable", detail: answer.detail });
    return true;
  }

  /** The network is restored: ask again for the bridge it refused, when one is owed. */
  function putBackBridgeOwedToNetwork(why: string): void {
    const owed = bridgeOwedToNetwork;
    if (owed === undefined) return;
    bridgeOwedToNetwork = undefined;
    LOGGER.info({ why, bridge_session_id: remoteControl.bridgeSessionId ?? "" }, "the network is restored; the Remote Control bridge it refused is asked for again");
    inBackground("Remote Control's put-back", reapplyRemoteControl(owed, "the network was restored"));
  }

  /** The remote prompts still waiting for a turn are let go with the query they came on. */
  function letRemotePromptsGo(why: string): void {
    if (remotePromptsWaiting.length === 0) return;
    LOGGER.info(
      { waiting: remotePromptsWaiting.length, why, uuids: remotePromptsWaiting.map((prompt) => prompt.uuid).join(",") },
      "prompts typed on claude.ai that were waiting for a turn are let go with their query; none of them started one",
    );
    remotePromptsWaiting = [];
  }

  /**
   * THE ONE PLACE A QUERY OF THIS SESSION IS OPENED: the session's own, a
   * replacement, a revision's fork and a parked keep-alive alike. It states
   * the session's auto-compaction in force, so every vendor process the
   * session opens holds the setting, and no call site can forget it.
   */
  function openQuery(spec: Omit<QuerySpec, "autoCompaction">): Promise<QueryLike> {
    return deps.createQuery({ ...spec, autoCompaction });
  }

  /** The session's profile; a query before StartSession set it is a bug. */
  function sessionProfile(): SessionProfile {
    if (profile === undefined) {
      throw new Error("shim session: a query was opened before StartSession fixed the session profile");
    }
    return profile;
  }

  // -- StartSession ---------------------------------------------------------

  /**
   * The pending start, and everything that settles it.
   *
   * {@link proveLive} resolves it on one answered control round-trip — the
   * signal a start normally settles on; `init` resolves it too, for a vendor
   * that still announces one first; {@link settleStartOnBlockingHook} rejects
   * it with the hook's own refusal text; {@link settleStartOnErrorResult} and
   * {@link settleStartOnQueryEnd} reject it with the vendor's; and this bound
   * rejects it with the bound named. Whichever lands first clears BOTH slots
   * and the timer, so the losers are inert rather than settling a start that a
   * later attempt owns.
   */
  function awaitInit(): Promise<void> {
    // EVERY ATTEMPT REPORTS ITS OWN EVIDENCE. A retry that inherited the
    // previous attempt's ledger would name messages this query never emitted.
    preInitKinds = [];
    preInitKindsDropped = 0;
    vendorStderrTail = "";
    vendorExit = undefined;
    return new Promise<void>((resolve, reject) => {
      const timeout = deps.initTimeoutMs ?? INIT_TIMEOUT_MS;
      startResolve = () => {
        clearPendingStart();
        resolve();
      };
      startReject = (reason) => {
        clearPendingStart();
        reject(reason);
      };
      if (timeout <= 0) return;
      const handle = setTimeout(() => {
        startReject?.(
          new VendorStartError(silentStartReason(timeout), "retryable", { name: "init_silence", ms: timeout }),
        );
      }, timeout);
      if (typeof (handle as { unref?: () => void }).unref === "function") {
        (handle as { unref: () => void }).unref();
      }
      startTimer = handle;
    });
  }

  /**
   * THE PROVEN-LIVE SIGNAL: one control round-trip, answered.
   *
   * A child that answers `supportedModels()` is spawned, connected and taking
   * work, which is the whole of what `StartSession` promises — the verb
   * resolves when a prompt can be ACCEPTED, not when the vendor has announced
   * anything. `init` is no longer waited for because it does not come until a
   * first turn does ({@link LIVE_SIGNAL_TIMEOUT_MS} states the grounding).
   *
   * THE SAME CALL THE OPENING ALREADY OWED. `SessionStarted.model_catalog` is
   * this answer, so the proof costs nothing extra and the catalog is in hand
   * before the opening is returned.
   *
   * NEVER REJECTS. Its failure is the START's failure while the start is still
   * pending; once something else has settled the start, a catalog that will not
   * answer is what it always was — a `SessionFault` on the catalog's own
   * component, which a later re-read can lift.
   */
  /**
   * The liveness bound THIS start gives the vendor: the base bound, doubled
   * for each start in a row the bound refused, up to the init bound.
   *
   * A HOST UNDER LOAD MAKES A HEALTHY CHILD SLOW, NOT WEDGED. At the base bound
   * alone, every retry killed a child that was seconds from answering and
   * cold-started another in its place, so a loaded host never started the
   * workspace and each retry loaded it further (2026-10-26: 33 starts in a row
   * on one workspace, five workspaces at once, with swap full). The first
   * start keeps the tight bound, so a wedged child is still reported in
   * seconds; each miss after it gives the next child twice as long.
   */
  function liveSignalBoundMs(): number {
    return liveSignalBound(
      deps.liveSignalTimeoutMs ?? LIVE_SIGNAL_TIMEOUT_MS,
      deps.initTimeoutMs ?? INIT_TIMEOUT_MS,
      liveSignalMisses,
    );
  }

  async function proveLive(active: QueryLike, boundMs: number): Promise<void> {
    // HOW LONG THE ANSWER TOOK is the measurement the bound is set from
    // (2026-10-17: a deploy restarting thirty shims at once tripped the 3s
    // bound 130 times, and no successful start said how close it came).
    const askedAtMs = deps.nowMs();
    try {
      modelCatalog = modelOptions(await withinBound(active.supportedModels(), boundMs, "supportedModels"));
      pushes.resolveComponent(MODEL_CATALOG_COMPONENT, 0);
      if (startResolve !== undefined) {
        LOGGER.info(
          { bound_ms: boundMs, answered_ms: deps.nowMs() - askedAtMs, models: modelCatalog.length },
          "the vendor answered a control request, so the child is proven live and the start settles on it",
        );
      }
      startResolve?.();
    } catch (err) {
      const detail = err instanceof Error ? err.message : String(err);
      if (startReject !== undefined) {
        // RETRYABLE whether the bound tripped or the call failed: a child that
        // cannot answer one control request yet is the 2026-10-02 shape, and
        // the next child may well answer it.
        const bound: VendorStartBound | undefined =
          err instanceof BoundExceededError ? { name: "live_signal", ms: err.boundMs } : undefined;
        if (bound !== undefined) liveSignalMisses += 1;
        // THE LIVENESS CALL'S OWN FAILURE SAYS WHOSE IT WAS: one that never
        // reached the API names an outage, a bound that tripped does not.
        startReject(
          new VendorStartError(
            `the vendor did not prove itself live: ${detail}`,
            "retryable",
            bound,
            classifyAgentFailure({ text: detail }).network ? "network" : "vendor",
          ),
        );
        return;
      }
      if (query !== active) return;
      pushes.fault(
        sessionFault({ kind: "vendorQueryFailed" }, MODEL_CATALOG_COMPONENT, `supportedModels failed: ${detail}`),
      );
    }
  }

  /**
   * A control round-trip with a bound, and the BOUND NAMED when it is reached.
   *
   * A request that never answers is indistinguishable from a wedged child, and
   * a reader who is only told "the start failed" cannot tell either from a slow
   * one — so the refusal says which call and how long it was given.
   */
  function withinBound<T>(work: Promise<T>, boundMs: number, call: string): Promise<T> {
    if (boundMs <= 0) return work;
    return new Promise<T>((resolve, reject) => {
      const handle = setTimeout(() => {
        reject(new BoundExceededError(call, boundMs));
      }, boundMs);
      if (typeof (handle as { unref?: () => void }).unref === "function") {
        (handle as { unref: () => void }).unref();
      }
      work.then(
        (value) => {
          clearTimeout(handle);
          resolve(value);
        },
        (err: unknown) => {
          clearTimeout(handle);
          reject(err instanceof Error ? err : new Error(String(err)));
        },
      );
    });
  }

  /** Disarm the pending start: whichever settler won, the losers go. */
  function clearPendingStart(): void {
    startResolve = undefined;
    startReject = undefined;
    if (startTimer !== undefined) {
      clearTimeout(startTimer);
      startTimer = undefined;
    }
  }

  /**
   * A HOOK THAT BLOCKS BEFORE `init` HAS BLOCKED THE SESSION'S OWN OPENING.
   *
   * The only hooks that can fire before the vendor announces the session are
   * its `SessionStart` ones, and the vendor gives a blocked one no further
   * answer — no `init`, no result, nothing. So the blocking text IS the start's
   * failure reason, and relaying it at once is what turns a sixty-second hang
   * into a prompt refusal that names the hook the user actually configured.
   *
   * A hook that merely FAILED, or that only printed a system message or extra
   * context, gates nothing: {@link hookBlockingText} is the single reading of
   * that difference, shared with the converter that draws the same hook.
   */
  function settleStartOnBlockingHook(message: SdkMessage): void {
    if (startReject === undefined) return;
    if (message.type !== "system" || message.subtype !== "hook_response") return;
    const blockingText = hookBlockingText(message);
    if (blockingText === undefined) return;
    LOGGER.error(
      {
        hook: message.hook_name,
        hook_event: message.hook_event,
        hook_id: message.hook_id,
        detail: blockingText,
      },
      "a hook blocked the session's opening; the start is refused with the hook's own reason",
    );
    // REJECTED: the hook is the user's configuration, and it will block the
    // next opening exactly as it blocked this one.
    startReject(
      new VendorStartError(
        `the vendor's ${message.hook_name} hook blocked the session from opening: ${blockingText}`,
        "rejected",
      ),
    );
  }

  /**
   * Every start this shim process runs, ONE AT A TIME (`starting`).
   *
   * A start that arrives while an earlier one is still in flight waits for it
   * to settle, and only then runs its own: the earlier one's session lock is
   * this process's own, and a start beside it collided with it and answered
   * `conversation_owned`, naming another process that did not exist (the
   * 2026-11-24T06:08Z handover: a daemon that abandoned its first StartSession
   * asked again while the first was still opening). After the wait the
   * ordinary path answers: `already_started` when the earlier start opened
   * the session, a start of its own when it was refused or failed. The wait
   * is bounded by the earlier start's own bounds, which always settle it.
   */
  /** The landing and standing a started session's system prompt was composed for. */
  function profileFacts(started: SessionProfile | undefined): Record<string, string> {
    if (started === undefined) {
      throw new Error("shim session: the session started with no profile recorded");
    }
    if (started.kind !== "agent") return { profile: started.kind };
    const standing = started.standing.kind === "lead" ? `lead:${started.standing.space}` : started.standing.kind;
    return { profile: "agent", landing: started.landing, standing };
  }

  async function startSession(
    request: shimv1.StartSessionRequest,
  ): Promise<shimv1.StartSessionResponse> {
    for (let earlier = starting.settling; earlier !== undefined; earlier = starting.settling) {
      const asked = {
        source: request.source.case ?? "",
        asked_vendor_session_id: request.source.case === "resume" ? request.source.value.vendorSessionId : "",
      };
      const waitBeganMs = deps.nowMs();
      LOGGER.info(asked, "StartSession waits for this shim's own earlier start, still in flight, to settle");
      const settled = await earlier;
      LOGGER.info(
        { ...asked, waited_ms: deps.nowMs() - waitBeganMs },
        "StartSession waited out this shim's own earlier start, which {earlier_start}",
        { earlier_start: settled },
      );
    }
    return starting.run(() => runStartSession(request), startSettledAs);
  }

  /** How a start settled, as a start that waited for it is told. */
  function startSettledAs(outcome: InFlightOutcome<shimv1.StartSessionResponse>): StartSettlement {
    if (outcome.kind === "rejected") return "failed";
    return outcome.value.result.case === "success" ? "started" : "refused";
  }

  /**
   * Take both kernel claims a session needs on INFORCE, or answer the refusal:
   * the session's, then the workspace's. With the workspace claimed, a vendor
   * child a dead shim left behind is ended and its carries dropped, unless
   * TAKING names the child this start takes over.
   */
  async function claimSession(inForce: string, taking?: HeldChildCut): Promise<shimv1.StartSessionResponse | undefined> {
    try {
      releaseLock = await acquireLock(inForce);
    } catch (err) {
      if (err instanceof LockHolderUnavailableError) return lockHolderUnavailable(err);
      // ONLY A GENUINE OWNER IS conversation_owned. Anything else the claim
      // threw is not a refusal this contract names, and is raised loudly.
      if (!(err instanceof LockHeldError)) throw err;
      LOGGER.debug(
        { vendor_session_id: inForce, cause: err.message },
        "refused StartSession: another shim holds this conversation's session lock",
      );
      return startSessionRefused(
        { kind: "conversationOwned" },
        `another process already owns vendor session ${JSON.stringify(inForce)}`,
      );
    }
    // THE WORKSPACE CLAIM, taken with the session claim and in the same fixed
    // order the lock module documents (session first, then workspace), so two
    // shims racing for the pair cannot take them in opposite orders. It lands
    // HERE rather than at process start because an inert shim owns no
    // conversation and must not exclude the live one it will replace.
    try {
      releaseWorkspaceLock = await acquireWorkspace(deps.env.cwd);
    } catch (err) {
      await releaseLock?.();
      releaseLock = undefined;
      if (err instanceof LockHolderUnavailableError) return lockHolderUnavailable(err);
      if (!(err instanceof LockHeldError)) throw err;
      LOGGER.debug(
        {
          workspace_dir: deps.env.cwd,
          lock_path: workspaceLockPath(deps.env.cwd),
          cause: err.message,
        },
        "refused StartSession: another shim holds this workspace's lock",
      );
      return startSessionRefused(
        { kind: "conversationOwned" },
        `another process already owns this workspace (${workspaceLockPath(deps.env.cwd)})`,
      );
    }
    if (taking !== undefined) return undefined;
    try {
      await childRecord.endLeftover();
      const dropped = dropCarries(deps.env.stateDir, workspaceKey);
      if (dropped > 0) LOGGER.info({ dropped }, "dropped the state another shim left for one that never attached; this start replaces it");
    } catch (err) {
      LOGGER.error({ cause: err, vendor_session_id: inForce }, "what an earlier shim left behind could not be cleared; the start is given up");
      await releaseClaims();
      throw err;
    }
    return undefined;
  }

  /** Give both claims back. */
  async function releaseClaims(): Promise<void> {
    await releaseLock?.();
    releaseLock = undefined;
    await releaseWorkspaceLock?.();
    releaseWorkspaceLock = undefined;
  }

  /** One start of this shim's session, run only through {@link startSession}. */
  async function runStartSession(
    request: shimv1.StartSessionRequest,
  ): Promise<shimv1.StartSessionResponse> {
    if (started) {
      return startSessionRefused(
        { kind: "alreadyStarted" },
        "this shim already started its session; one shim serves exactly one",
      );
    }
    const source = request.source;
    if (source.case === undefined) {
      throw new Error("shim session: StartSession reached the engine with no source");
    }
    if (source.case === "attach") return attachSession(request, source.value);
    // THE NAME IS RECORDED BEFORE ANY QUERY: every query this session creates
    // states it in the system prompt.
    workspaceName = request.workspaceName;
    profile = profileFromProto(request.profile);
    autoCompaction = startingAutoCompaction(request.profile);
    // WHEN THIS ATTEMPT BEGAN, for the failed start's record: how long the
    // vendor was given before the start was refused is half its diagnosis.
    const startBeganMs = deps.nowMs();
    let vendorSessionId: string;
    let clearedTo: string | undefined;
    let facts: TranscriptFacts | undefined;
    /**
     * Did this start compact the conversation on its way in?
     *
     * Only a cold-gate compaction narrates, and only this attempt's own: a
     * `pay` or `clear` answer to the same gate cut nothing, and a resume with
     * no gate at all has no compaction to be the `started` phase of.
     */
    let coldCompacted = false;
    // No initializer: BOTH source arms below set it, and a third arm that
    // forgot to would be a compile error rather than a silent empty model.
    let requestedModel: string;
    if (source.case === "fresh") {
      // A retry of an attempt that already recorded rows resumes ITS id: minting
      // a second one would key the retry's rows to a book the first attempt's
      // rows are not on.
      vendorSessionId = recordedOriginalVendorSessionId ?? mintSessionId();
      rolledBackTurns.clear();
      inheritedBooks = [];
      requestedModel = normalizeModel(source.value.model?.name ?? "");
      if (source.value.permissionMode !== undefined) permissionMode = source.value.permissionMode;
    } else {
      vendorSessionId = source.value.vendorSessionId;
      // THE DAEMON'S LIST IS THE WHOLE TRUTH at a resume: it replaces whatever
      // an earlier start of this process held.
      rolledBackTurns.clear();
      for (const turn of source.value.rolledBackTurns) rolledBackTurns.add(turn.value);
      inheritedBooks = [...source.value.inheritedBooks];
      facts = readTranscriptFacts(
        transcriptPath(deps.env.configDir, deps.env.cwd, vendorSessionId),
      );
      if (facts === undefined) {
        return startSessionRefused(
          { kind: "unknownSession" },
          `no transcript exists for vendor session ${JSON.stringify(vendorSessionId)} in this workspace`,
        );
      }
      // THE MODE IS THE DAEMON'S RECORD, NEVER THE TRANSCRIPT'S, which states
      // the mode of whatever last wrote to it (endpoint_start_session.proto).
      if (source.value.permissionMode !== undefined) permissionMode = source.value.permissionMode;
      // THE WORKSPACE'S MODEL OUTRANKS THE TRANSCRIPT'S. A switch nobody has
      // prompted on yet is in no response, so the transcript would bring the
      // session back on the model the user had left; the daemon names the
      // user's choice (StartSessionResume.model) and only a workspace it holds
      // none for reads the transcript's last response model back.
      // NEVER THE `<synthetic>` MARKER: the facts reader already skips the
      // records the CLI wrote itself, and the normalize here is the same rule
      // at the one assignment every launch reads, so no other source of a
      // marker can reach the SDK option either.
      requestedModel = normalizeModel(source.value.model?.name ?? facts.lastModel ?? "");
      // A CONVERSATION ROLLED BACK TO EMPTY STARTS OVER FRESH. Its transcript
      // holds nothing live (engine/rollback.ts, `liveEnd`), so there is no
      // context to resume or to judge cold: the session binds a newly minted
      // vendor id, exactly as the cold gate's clear does, and announces the
      // rotation.
      const emptiedBy = rolledBackToEmpty(vendorSessionId);
      if (emptiedBy !== undefined) {
        clearedTo = mintSessionId();
        LOGGER.info(
          { previous_vendor_session_id: vendorSessionId, vendor_session_id: clearedTo, prompt_uuid: emptiedBy },
          "the conversation was rolled back to empty; the session starts it as a fresh vendor session",
        );
      } else {
        const remediation = source.value.coldRemediation;
        // NEVER A MODEL SWITCH AT A RESUME. The model a resume names is the
        // user's own choice, whose switch was judged when it was made
        // (setSessionModel), and a model recovered from the transcript is the one
        // it last ran on. Only a lapse is judged here.
        const cold = judgeCold(facts, coldNowMs(), undefined);
        if (cold !== undefined && remediation === undefined) {
          LOGGER.debug(
            { vendor_session_id: vendorSessionId, reason: cold, context_tokens: facts.contextTokens },
            "refused a cold resume because the caller named no remediation for its stated cost",
          );
          return startSessionRefused(
            { kind: "cold", cold: sessionCold(facts, cold, requestedModel) },
            `resuming this conversation is a cold read of ${facts.contextTokens} tokens (${cold})`,
          );
        }
        // A PAID GATE'S READ IS PAID BY THE SESSION'S FIRST REAL TURN, which
        // its spend counts as the gate's answer (engine/vendor-spend.ts).
        if (cold !== undefined && remediation?.remediation.case === "pay") measurements.vendorSpend.noteColdGatePaid();
        const remedy = applyColdRemediation(remediation, vendorSessionId);
        // THE HANDOVER FROM THE COMPACTION TO THE SESSION ITSELF. The
        // compaction's own work is over (SummarizeConversation): what remains
        // is the resume this whole gate answer was for, and it is the second
        // half of the wait the user is sitting through.
        if (remediation?.remediation.case === "compact") {
          coldCompacted = true;
          pushColdCompactionPhase(
            conversationv1.SessionCompactionPhase.RESUMING,
            LOGGER.message("the cold gate's compaction is done; resuming the session from its summary"),
          );
        }
        if (remedy.kind === "cleared") {
          clearedTo = remedy.vendorSessionId;
          // /clear KEEPS THE SESSION IDENTITY AND DISCARDS THE CONTEXT, and the
          // cheapest declared way to do that is to bind FRESH under a newly
          // minted vendor session id: no API call, no transcript rewrite, and the
          // AgentId is unaffected because R9 fixes it to the ORIGINAL id. The
          // rotation is announced on WatchSession like any other.
        }
      }
    }
    const inForce = clearedTo ?? vendorSessionId;
    const unclaimed = await claimSession(inForce);
    if (unclaimed !== undefined) return unclaimed;
    const brandNew = source.case === "fresh" || facts === undefined;
    // WHETHER THIS WORKSPACE ALREADY HAD AN IDENTITY, read BEFORE one is
    // settled. It is the only thing that tells an identity this attempt minted
    // apart from one an earlier session established, and the abandonment path
    // below may only discard the former.
    const identityWasPersisted = (await identityStore.read()) !== undefined;
    // A REBIND IS A RESUME THAT MOVES THE BOOK. `rebind` is set only by a
    // BindWorkspaceSession, and it is the one resume whose identity is the
    // RESUMED conversation's rather than the workspace's persisted one — the
    // workspace is on a different conversation now. Every other resume leaves
    // it unset and keeps the persisted id.
    const rebinding = source.case === "resume" && source.value.rebind !== undefined;
    identity = brandNew
      ? await SessionIdentity.fresh(identityStore, () => vendorSessionId)
      : await SessionIdentity.resume(identityStore, vendorSessionId, { rebind: rebinding });
    // NAME THE WRITER BEFORE ANYTHING IS WRITTEN. A row is keyed by the
    // conversation's ORIGINAL vendor session id, which is exactly what the
    // identity just settled — and a write attempted before this raises rather
    // than landing rows under a name no replay could absorb against.
    deps.persistence.setProducer(identity.originalVendorSessionId);
    // THE REGISTRATION ORDER, STATED AT THE ONE POINT THAT KNOWS IT. A book is
    // registered by the first write that names its agent, and a FRESH start's
    // AgentId is a uuid minted moments ago — so the store provably holds no row
    // for it, and will not until this session writes. The daemon opens the main
    // agent's watch before any turn, exactly as the endpoint contract tells it
    // to, so without this the record plane probed the store for an answer it
    // already had and collected `unknown_agent` refusals on every healthy
    // bring-up. Only a FRESH id qualifies: a resumed conversation's id was
    // minted by an earlier session that may well have written under it.
    if (source.case === "fresh") deps.persistence.noteAgentMinted(identity.agentId.value);
    if (clearedTo !== undefined) {
      // The AgentId does not move; only the resume handle does, and the
      // rotation is announced exactly like a vendor-initiated one.
      pushes.push(await identity.rotate(clearedTo));
    }
    // ARMED BEFORE THE QUERY EXISTS, so the vendor's load of its skills never
    // precedes the watch (see `skillWatch`). A retried start arms nothing new.
    skillWatch.start();
    effectiveModel = requestedModel;
    try {
      const initialized = awaitInit();
      // The start can be settled by a blocking hook BEFORE `startQuery` has
      // even returned, and a rejection nobody is awaiting yet is an unhandled
      // one. This attaches the handler now; `await initialized` below still
      // throws the same reason.
      initialized.catch(() => undefined);
      // BEFORE THE VENDOR READS IT, and under this shim's claims on the
      // conversation, so no vendor process holds the file.
      if (!brandNew && clearedTo === undefined) {
        repairConversation(vendorSessionId);
      }
      let child: QueryLike;
      try {
        child =
          brandNew || clearedTo !== undefined
            ? await startQuery({ kind: "fresh", sessionId: inForce })
            : await startQuery({ kind: "resume", resumeSessionId: vendorSessionId }, resumeAtLiveEnd(vendorSessionId));
      } catch (createErr) {
        // REJECTED: the query could not even be constructed — the SDK would
        // not load, the vendor gate forbade it, or the SDK refused the options
        // — and none of those changes between one attempt and the next. A
        // child that spawns and then dies is NOT this path: it reaches the
        // message loop and settles the start as a query that ended.
        throw new VendorStartError(createErr instanceof Error ? createErr.message : String(createErr), "rejected");
      }
      // THE PROOF THE START SETTLES ON, issued the moment the child exists.
      // It runs BESIDE the other settlers rather than instead of them: a
      // blocking hook, an error result or a query that ends can still land
      // first and refuse the start with its own reason, and each of those is
      // the more specific account of the same child.
      const liveBoundMs = liveSignalBoundMs();
      if (liveSignalMisses > 0) {
        LOGGER.info(
          { bound_ms: liveBoundMs, misses_in_a_row: liveSignalMisses },
          "the liveness bound refused the last starts in a row; this start gives the vendor longer to prove itself live",
        );
      }
      const live = proveLive(child, liveBoundMs);
      await initialized;
      // AND THE CATALOG IS IN HAND BEFORE THE OPENING IS ANSWERED. When the
      // round-trip is what settled the start this has already resolved; when
      // `init` beat it, this is the wait that keeps `SessionStarted` whole.
      await live;
    } catch (err) {
      // A FAILED START LEAVES THE ENGINE AS IT FOUND IT. The next StartSession
      // is a fresh attempt that settles its OWN identity, so every trace of
      // this one goes: both kernel claims, the writer's name, and — when this
      // attempt is what minted it — the persisted identity. Leaving the writer
      // named is what made the retry hit the re-key guard and escape as an
      // unhandled `Internal` on a verb that has a typed refusal for every real
      // condition.
      //
      // THE HELD CUTS ARE NOT WRITTEN YET: they land after this block precisely
      // so this attempt's own compaction is not stranded by it. What the shim
      // does NOT control is the vendor, which writes through the converter the
      // moment its query is live — so whether the name is still free is a
      // question asked, not assumed.
      // WHAT THE VENDOR DID SAY, BEFORE ANY OF IT IS THROWN AWAY. Recorded at
      // info because a start that failed is exactly when the reader needs the
      // kinds: the grounded silent resume had a `SessionStart:resume` hook
      // start and succeed, and nothing said so anywhere.
      const label = startFailureLabel(err);
      LOGGER.info(
        {
          vendor_session_id: inForce,
          binding: brandNew || clearedTo !== undefined ? "fresh" : "resume",
          // WHAT THE DAEMON IS TOLD, AND WHY: the retry label this refusal
          // carries, how long the vendor was given, and the bound that tripped
          // when one did ("" and -1 when the start failed on an answer).
          retry: label.retry,
          elapsed_ms: deps.nowMs() - startBeganMs,
          bound: label.bound?.name ?? "",
          bound_ms: label.bound?.ms ?? -1,
          // THE CHILD AS IT STOOD WHEN THE START FAILED, before the teardown
          // below closes it: alive means no exit was observed this attempt.
          vendor_child_alive: vendorExit === undefined,
          vendor_exit_code: vendorExit?.code ?? -1,
          vendor_exit_signal: vendorExit?.signal ?? "",
          vendor_spawn_errno: vendorExit?.spawnErrno ?? "",
          pre_init_messages: preInitKinds.length + preInitKindsDropped,
          pre_init_kinds: preInitKinds.join(","),
          vendor_stderr: vendorStderrTail.trim(),
          // THE SPAWN'S OWN FACTS, on the one record a failed start always
          // writes: which directory the vendor was pointed at, and which
          // account root and trust key govern it. A reader chasing a silent
          // start otherwise has to reconstruct both from the daemon's side.
          config_dir: deps.env.configDir,
          trust_root: trustRoot(deps.env.cwd),
        },
        "what the vendor emitted before the start failed",
      );
      // NO ORPHANED VENDOR CHILD. `startQuery` returning means a child is
      // running, and the failure path used to walk away from it: the retry then
      // opened a SECOND child on the same conversation, two writers on one
      // transcript, and the first went on burning a session slot for the life
      // of the shim. Cleared BEFORE it is closed so its own loop reads as the
      // released query it now is rather than as the live session dying.
      const orphan = query;
      if (orphan !== undefined) {
        query = undefined;
        endVendorProcessWork("a failed start closed the vendor query it had opened");
        prompts?.close();
        prompts = undefined;
        letQueryGo();
        abort = undefined;
        closeQuery(orphan);
        LOGGER.info({ vendor_session_id: inForce }, "closed the vendor query the failed start had opened");
      }
      await releaseClaims();
      // ...UNLESS THE VENDOR ALREADY SPOKE. `startQuery` returning means the
      // query is live, and everything it emitted before the refusal went
      // through the converter's `persist` — a `SessionStart` hook that blocks
      // the opening emits exactly that. Those rows carry the producer name, so
      // the name is no longer free: un-naming it would throw out of a verb that
      // has a typed refusal for every real condition, and forgetting the file
      // behind it would strand the rows on a book nothing names again. The
      // identity stands instead, and the retry re-announces the same one —
      // which `setProducer` takes as the no-op it is.
      const recorded = deps.persistence.producerHasWrittenRows();
      if (recorded) {
        recordedOriginalVendorSessionId = identity.originalVendorSessionId;
        LOGGER.info(
          {
            original_vendor_session_id: identity.originalVendorSessionId,
            detail: "rows were written before the start was refused",
          },
          "keeping the identity a failed start recorded under: the record plane already carries this conversation",
        );
      } else {
        deps.persistence.clearProducer();
        if (!identityWasPersisted) await identityStore.forget();
      }
      identity = undefined;
      const detail = withVendorStderr(err instanceof Error ? err.message : String(err));
      LOGGER.error({ cause: detail, retry: label.retry, failure_cause: label.cause }, "the vendor query could not be started");
      return refuseVendorStart(label.retry, label.cause, detail, label.apiFailure);
    }
    // THE HELD CUTS, NOW KEYABLE AND NOW SAFE TO KEY. Written AFTER the query
    // is up rather than before it: a row landed under a producer the failure
    // path then abandons would strand one conversation's rows under a name
    // nothing else ever uses again. They are still the FIRST rows this session
    // writes, in the order they happened, so the compaction the cold gate just
    // performed is on the first page a consumer opens.
    if (pendingContextCuts.length > 0) {
      const held = pendingContextCuts.splice(0, pendingContextCuts.length);
      LOGGER.debug({ held: held.length }, "writing the context cuts held until the session had an identity");
      for (const { cut, boundary } of held) writeContextCut(cut, boundary);
    }
    started = true;
    // THE CATALOG IS ALREADY IN HAND: `proveLive` pulled it, because that pull
    // IS the round-trip the start settled on. Pulling it a second time here
    // would spend a control call to learn what the opening already knows.
    //
    // EACH AWAITED STEP FROM HERE TO `session started` IS TIMED. On the boot of
    // 2026-09-27 20:52:08 the gap between the proven-live signal and `session
    // started` was 8.5s to 21.4s per shim, and nothing said which step spent
    // it. The durations ride the `session started` record.
    const mcpStatusFrom = deps.nowMs();
    // A RESUMED CONVERSATION'S FIRST REQUEST MUST NOT LEAVE WHILE A SERVER IS
    // STILL CONNECTING (engine/mcp-settle.ts): it would re-render the history's
    // tool announcements and miss the prompt cache. A fresh conversation has
    // no history to re-render.
    if (query !== undefined && source.case !== "fresh" && deps.skipMcpSettle !== true) {
      const active = query;
      await awaitMcpSettled({
        read: () => active.mcpServerStatus(),
        sleep: deps.mcpSettleSleep ?? ((ms) => new Promise<void>((resolve) => setTimeout(resolve, ms))),
        nowMs: deps.nowMs,
        ...(deps.mcpSettleBoundMs === undefined ? {} : { boundMs: deps.mcpSettleBoundMs }),
      });
    }
    if (query !== undefined) await pushMcpServerStatus();
    const liveWorkFrom = deps.nowMs();
    const liveWork = await reconcile();
    const mcpStatusMs = liveWorkFrom - mcpStatusFrom;
    const liveWorkMs = deps.nowMs() - liveWorkFrom;
    // THE CADENCE BEGINS BEFORE SUCCESS RETURNS: a session that is never
    // prompted still has a cache worth keeping warm. IT IS ANCHORED TO THE
    // CONVERSATION'S LAST REQUEST, read off the transcript by the same reading
    // the cold gate judged, never to this process's start: a restart must not
    // push the next beat past the cache's expiry (engine/keepalive.ts).
    // Judged on the cold gate's clock, because it is the transcript's instants
    // it judges.
    cadence = newCadence();
    const cacheAnchor = startingCacheAnchor(facts, clearedTo, coldCompacted);
    // THE MAIN LOOP'S LAST CALL IS THE TRANSCRIPT'S, so the session's first
    // call is judged against the request it resumes after, not as a first call.
    measurements.vendorSpend.seedMain(facts);
    if (coldCompacted) measurements.vendorSpend.noteCompaction();
    // EVERY SESSION IS BORN HELD AND STAYS HELD (owner ruling, 2026-10-26):
    // the daemon drives every keep-alive (shim.v1.SendKeepalive), so the
    // cadence never schedules a beat of its own. Held, it projects the lapse
    // the daemon times its beats and its backlog countdown from.
    cadence.hold();
    cadence.start(cacheAnchor.anchor, cacheAnchor.reason);
    pushModel();
    pushPermissionMode();
    await pushAppliedEffort();
    // THE CONTEXT READING IS NOT AWAITED EITHER. `getContextUsage` is a vendor
    // round-trip whose time is the API's: 571ms at the median, 44s at p99, and
    // 225s on 2026-10-20 21:50, when a start that had already proven its child
    // live waited it out until the daemon's StartSession bound gave up on the
    // start and left the workspace start_failed. The reading reaches every
    // watch through the push table whenever the vendor answers it.
    void pushContextUsage();
    // THE PLAN USAGE IS NOT AWAITED, for the context reading's reason: it is a
    // vendor round-trip, and the opening owes nobody the figures.
    void pushPlanUsage();
    pushSessionTitle();
    // THE COMMAND CATALOG IS NOT AWAITED: the opening owes nobody the list,
    // and the push table replays it to every watch that opens after it lands.
    void pushCommandCatalog();
    // The readiness signal, and the reason a consumer may open WatchSession
    // before anything else exists.
    pushes.push(pushes.diagnostics());
    // The build sha and SDK version are the PROCESS's, injected at
    // construction. The agent binary version comes from the SDK's own bundled
    // manifest — which is why the opening can state it without `init`, whose
    // `claude_code_version` arrives with the first turn and OVERWRITES the
    // manifest's answer when the two disagree (the running binary outranks the
    // packaged declaration). `requireSessionRuntime` still refuses to build the
    // message when NEITHER source has one: that is the presence rule doing its
    // job, and the start fails saying so rather than sending a sentinel.
    const runtime = requireSessionRuntime();
    const started_ = create(conversationv1.SessionStartedSchema, {
      vendorSessionId: identity.vendorSessionId,
      runtime: create(conversationv1.SessionRuntimeSchema, {
        shimBuildSha: deps.runtime.shimBuildSha,
        sdkVersion: deps.runtime.sdkVersion,
        agentBinaryVersion: runtime.agentBinaryVersion,
      }),
      effectiveModel: create(conversationv1.AgentModelSchema, { name: effectiveModel }),
      permissionMode,
      modelCatalog,
      liveWork,
      vendorActivity: vendorActivity(),
      mainAgent: identity.agentId,
      contract: conversationv1.SessionContract.RESPONSE_WAIT_LEVEL,
    });
    // KEPT SO A LATER WATCH CAN BE TOLD. A daemon that adopts an already-started
    // shim (crash boot, handover) was not there for this announcement, and the
    // shim's own state is the only place it survives: WatchSession re-states it
    // once per watch, with the live membership refreshed to NOW (landing 7).
    announcedStart = started_;
    LOGGER.info(
      {
        vendor_session_id: identity.vendorSessionId,
        original_vendor_session_id: identity.originalVendorSessionId,
        model: effectiveModel,
        live_work: liveWork.length,
        mcp_status_ms: mcpStatusMs,
        live_work_ms: liveWorkMs,
        // THE LANDING AND STANDING THE SYSTEM PROMPT WAS COMPOSED FOR, so a
        // session missing its landing rules leaves a record of what it was
        // given (2026-12-21: a lead holding queue bypass mode ran without the
        // bypass section, and nothing recorded which landing it started with).
        ...profileFacts(profile),
      },
      "session started",
    );
    // THE LAST PHASE, AND ONLY ON THE PATH THAT HAD A COMPACTION. It is pushed
    // after the start is whole so a consumer that draws `started` is drawing a
    // session it can immediately prompt.
    if (coldCompacted) {
      pushColdCompactionPhase(
        conversationv1.SessionCompactionPhase.STARTED,
        LOGGER.message("the session resumed from the cold gate's compaction is up"),
      );
    }
    // THE START REACHED THE VENDOR, so whatever outage an earlier attempt saw
    // is over (conversation.v1 SessionFaultNetworkUnreachable).
    noteNetworkReach({ kind: "reached" });
    return startSessionStarted(started_);
  }

  /**
   * The `vendor_start_failed` refusal, and — for a start the NETWORK failed —
   * the network fault stated FIRST on the session stream, so the daemon reads
   * the outage from the shim's own diagnostics while it retries
   * (`StartSessionVendorStartRetryable.cause`).
   */
  function refuseVendorStart(
    retry: VendorStartRetry,
    cause: VendorStartCause,
    detail: string,
    apiFailure?: conversationv1.ApiRequestFailed,
  ): shimv1.StartSessionResponse {
    if (retry === "retryable" && cause === "network") noteNetworkReach({ kind: "unreachable", detail });
    return startSessionRefused({ kind: "vendorStartFailed", retry, cause, apiFailure }, detail);
  }

  /**
   * THE NETWORK FAULT'S ONE DOOR: an outage opens (or restates) it, and the
   * first request that reaches the vendor resolves it -- or, when no request
   * comes, the network-resume loop's first "reachable" answer does.
   */
  function noteNetworkReach(reach: NetworkReach): void {
    if (reach.kind === "unanswered") {
      networkResume.suspect(reach.detail);
      return;
    }
    if (reach.kind === "unreachable") {
      pushes.fault(sessionFault({ kind: "networkUnreachable" }, NETWORK_COMPONENT, reach.detail));
      networkResume.faultOpened();
      // A RETRY WAITING OUT ITS INTERVAL moves onto the latch, so no timer
      // fires a retry into the outage.
      vendorErrorRetry.networkFaultOpened();
      return;
    }
    networkResume.faultResolved();
    pushes.resolveComponent(NETWORK_COMPONENT, 0);
    // THE LATCH, AFTER THE FAULT RESOLVED: a request that reached the vendor
    // ends the fault as surely as the probe's answer, so the retry that
    // waited for the network is made now rather than never.
    vendorErrorRetry.networkFaultResolved();
    putBackBridgeOwedToNetwork("a request reached the vendor");
  }

  type Remedy = { kind: "none" } | { kind: "cleared"; vendorSessionId: string };

  /**
   * What a resume's cold remediation does to the start. None of them asks
   * the vendor anything: `compact` names the compaction the preceding
   * SummarizeConversation already made, so the start's time is the opening's
   * alone.
   */
  function applyColdRemediation(
    remediation: conversationv1.SessionColdRemediation | undefined,
    vendorSessionId: string,
  ): Remedy {
    if (remediation === undefined) return { kind: "none" };
    switch (remediation.remediation.case) {
      case "pay":
        LOGGER.debug({ vendor_session_id: vendorSessionId }, "cold remediation: paying for the read");
        return { kind: "none" };
      case "clear": {
        const minted = mintSessionId();
        LOGGER.debug(
          { previous_vendor_session_id: vendorSessionId, vendor_session_id: minted },
          "cold remediation: CLEAR — binding a newly minted vendor session id, which discards the context and costs no API call; the AgentId is unaffected (R9)",
        );
        return { kind: "cleared", vendorSessionId: minted };
      }
      case "compact": {
        // THE COMPACTION WAS MADE BEFORE THE START, on this shim. A start
        // naming one that was not is the daemon skipping its summary: the
        // resume would read the whole conversation it was told is compacted.
        if (compactedForStart !== vendorSessionId) {
          const err = new Error(
            `shim session: StartSession named a compact remediation for vendor session ${JSON.stringify(vendorSessionId)}, but no SummarizeConversation on this shim compacted it (compacted: ${JSON.stringify(compactedForStart ?? "")})`,
          );
          LOGGER.error(
            {
              vendor_session_id: vendorSessionId,
              compacted_vendor_session_id: compactedForStart ?? "",
              invariant_violation: "a compact start follows a compaction of the same conversation on the same shim",
              cause: err.message,
            },
            "refused StartSession: its compact remediation names a compaction this shim never made",
          );
          throw err;
        }
        compactedForStart = undefined;
        LOGGER.debug({ vendor_session_id: vendorSessionId }, "cold remediation: COMPACT — resuming the conversation this shim compacted");
        return { kind: "none" };
      }
      default:
        return { kind: "none" };
    }
  }

  /**
   * The summarizer's failure as SummarizeConversation states it, labeled by
   * the summarizer's own cause; for a failure the NETWORK caused, the network
   * fault is stated first on the session stream, as a failed start's is.
   */
  function refuseSummary(
    retry: VendorStartRetry,
    detail: string,
    apiFailure: conversationv1.ApiRequestFailed | undefined,
    context: Record<string, unknown>,
  ): shimv1.SummarizeConversationResponse {
    const cause: VendorStartCause =
      retry === "retryable" && classifyAgentFailure({ text: detail }).network ? "network" : "vendor";
    LOGGER.info(
      { ...context, retry, failure_cause: cause, api_failure: apiFailure?.kind.case ?? "", cause: detail },
      "refused SummarizeConversation: the summarizer did not complete",
    );
    if (cause === "network") noteNetworkReach({ kind: "unreachable", detail });
    return summarizeConversationRefused({ kind: "summarizerFailed", retry, cause, apiFailure }, detail);
  }

  /**
   * SummarizeConversation: the cold gate's compaction of the conversation the
   * next StartSession resumes, or the summary of another conversation the
   * daemon carries into it. Its own call, so the start's bound never covers a
   * summarizer whose time grows with the conversation it reads.
   */
  async function summarizeConversation(
    request: shimv1.SummarizeConversationRequest,
  ): Promise<shimv1.SummarizeConversationResponse> {
    const use = request.use;
    const summarizer = request.summarizer;
    if (use.case === undefined || summarizer === undefined) {
      // The validator refuses both before the engine is reached.
      throw new Error("shim session: SummarizeConversation reached the engine with no use or no summarizer");
    }
    const model = summarizer.model?.name ?? "";
    const context = { use: use.case, vendor_session_id: use.value.vendorSessionId, requested_model: model, scope: summarizer.scope };
    if (started) {
      const detail = "this shim already started its session; a summary is asked before the start";
      LOGGER.info(context, "refused SummarizeConversation: {detail}", { detail });
      return summarizeConversationRefused({ kind: "alreadyStarted" }, detail);
    }
    if (use.case === "carry") {
      const carried = await carrySummary(use.value.vendorSessionId, model, summarizer.scope);
      return carried.ok
        ? summarizeConversationCarried(carried.text)
        : refuseSummary(carried.retry, carried.error, carried.apiFailure, context);
    }
    const vendorSessionId = use.value.vendorSessionId;
    // THE SUMMARIZER READS THE TRANSCRIPT, before any session of this shim.
    repairConversation(vendorSessionId);
    const facts = readTranscriptFacts(transcriptPath(deps.env.configDir, deps.env.cwd, vendorSessionId));
    if (facts === undefined) {
      LOGGER.info(context, "refused SummarizeConversation: the conversation to compact has no transcript in this workspace");
      return summarizeConversationRefused(
        { kind: "unknownSession" },
        `no transcript exists for vendor session ${JSON.stringify(vendorSessionId)} in this workspace`,
      );
    }
    // THE SUMMARY IS OF THE LIVE CONVERSATION: the daemon's rolled-back turns
    // replace whatever this process held, as a start's do.
    rolledBackTurns.clear();
    for (const turn of use.value.rolledBackTurns) rolledBackTurns.add(turn.value);
    compactedForStart = undefined;
    const outcome = await compact(vendorSessionId, facts, model, summarizer.scope);
    if (!outcome.ok) return refuseSummary(outcome.retry, outcome.error, outcome.apiFailure, context);
    compactedForStart = vendorSessionId;
    return summarizeConversationCompacted(facts.contextTokens, outcome.tokensAfter);
  }

  /**
   * The cold gate's compaction, on a HEADLESS INFERENCE call that holds no
   * session (summarize). The user is waiting on it, so every phase is narrated.
   *
   * The conversation's transcript receives the compaction's own two records
   * and nothing else: the summarizer reads the transcript and never writes it.
   */
  async function compact(
    vendorSessionId: string,
    facts: TranscriptFacts,
    model: string,
    scope: conversationv1.SessionCompactScope,
  ): Promise<
    | { ok: true; summary: string; tokensAfter: number }
    | { ok: false; error: string; retry: VendorStartRetry; apiFailure: conversationv1.ApiRequestFailed | undefined }
  > {
    const transcript = transcriptPath(deps.env.configDir, deps.env.cwd, vendorSessionId);
    const startedAtMs = deps.nowMs();
    /** Narrate one phase, to the fan-out and to the log. */
    const phase = (
      which: conversationv1.SessionCompactionPhase,
      figures: Partial<CompactionFigures> & { error?: string },
      said: LogMessage,
    ): void => narrateCompactionPhase(which, figures, said, model, { vendor_session_id: vendorSessionId });
    /**
     * A compaction that did not complete, said once to both surfaces, with
     * whether asking again can help — the start it gates carries that label —
     * and the API's refusal of the summarizer when the failure was one.
     */
    const failed = (
      error: string,
      retry: VendorStartRetry,
      apiFailure?: conversationv1.ApiRequestFailed,
    ): { ok: false; error: string; retry: VendorStartRetry; apiFailure: conversationv1.ApiRequestFailed | undefined } => {
      phase(
        conversationv1.SessionCompactionPhase.FAILED,
        { tokensBefore: facts.contextTokens, error },
        LOGGER.message("the cold gate's compaction did not complete"),
      );
      LOGGER.debug(
        { vendor_session_id: vendorSessionId, retry, api_failure: apiFailure?.kind.case ?? "" },
        "labeled the failed compaction",
      );
      return { ok: false, error, retry, apiFailure };
    };
    coldCompactionFigures = undefined;
    coldCompactionRequestedModel = model;
    // BEFORE THE CALL, NOT AFTER IT. Reading the transcript and creating the
    // headless call are themselves part of the minute the user is waiting
    // through, so a frame that waited for the call to exist would leave the
    // opening of the wait unnarrated.
    phase(
      conversationv1.SessionCompactionPhase.SUMMARIZING,
      { tokensBefore: facts.contextTokens },
      LOGGER.message("the cold gate is summarizing the conversation on a headless inference call"),
    );
    const asked = await summarize(vendorSessionId, model, scope);
    if (!asked.ok) {
      // A QUERY THAT NEVER RAN OR BROKE MID-STREAM is a compaction the
      // conversation's record states as failed; an answer that came back
      // unusable cut nothing, and states nothing.
      if (asked.stream) writeContextCut(contextCutFailed(asked.error));
      return failed(asked.error, asked.retry, asked.apiFailure);
    }
    const summary = asked.summary;
    const outputTokens = asked.outputTokens;
    const spend = { model: asked.model, tokens: asked.spentTokens };
    // THE SESSION'S OWN MODE: the last one the conversation's live chain
    // states, which only the user's own turns write now that the summarizer
    // holds no session. Absent from every record, it is the mode a start with
    // no transcript to read would take.
    const vendorMode = asked.mode ?? toVendorPermissionMode(permissionMode);
    try {
      const durationMs = deps.nowMs() - startedAtMs;
      const lines = compactionLines({
          ambient: readAmbient(transcript),
          summary,
          preTokens: facts.contextTokens,
          // What remains in context after compaction IS the summary, so the
          // summary's own output tokens are the honest "after" figure. Nothing
          // in the declared surface reports a post-compaction context size for
          // a compaction the shim performed.
          postTokens: outputTokens,
          durationMs,
          trigger: "manual",
          atMs: deps.nowMs(),
          // THE CONVERSATION'S OWN MODE, so the summary line states no change
          // of mode; a parked keep-alive runs in the mode it reads here.
          permissionMode: vendorMode,
      });
      appendCompactionLines(transcript, lines);
      // THE COMPACTION IS A BOUNDARY. Whatever the anchor named is on the far
      // side of the summary now, so the next real prompt after keep-alives
      // carries them rather than resuming at a uuid this cut may have orphaned.
      rewind.clearAnchor("the shim compacted the conversation");
      rewindWatch = undefined;
      // THE CUT IS THE BOUNDARY JUST APPENDED: the sidecar folds that same
      // record out of the transcript, so both writes name one store entry.
      writeContextCut(
        contextCutCompacted({
          summary,
          tokensBefore: facts.contextTokens,
          tokensAfter: outputTokens,
          durationMs,
          requested: true,
        }),
        lines.boundaryUuid,
      );
      coldCompactionFigures = { tokensBefore: facts.contextTokens, tokensAfter: outputTokens, spend };
      phase(
        conversationv1.SessionCompactionPhase.SUMMARIZED,
        coldCompactionFigures,
        LOGGER.message("the cold gate's summary came back and the compaction boundary was appended to the transcript"),
      );
      return { ok: true, summary, tokensAfter: outputTokens };
    } catch (err) {
      // THE TRANSCRIPT THAT COULD NOT BE WRITTEN meets the same failure on the
      // next attempt (rejected).
      const error = err instanceof Error ? err.message : String(err);
      writeContextCut(contextCutFailed(error));
      return failed(error, "rejected");
    }
  }

  /**
   * THE ONE SUMMARIZER: the conversation VENDORSESSIONID at its live end, read
   * off its transcript and rendered as text (engine/conversation-text.ts),
   * asked the compaction prompt for SCOPE on MODEL (the account's default when
   * empty) through a HEADLESS INFERENCE call (deps.createInference), which
   * takes no tools, carries no agent system prompt and holds no session: no
   * record of it can ever reach any transcript. A conversation larger than one
   * call reads is summarized in parts, oldest first, each carrying the summary
   * so far.
   *
   * The cold gate's compaction and a resume's carried summary both ask it, so
   * they agree on what a summary is and on how a failure is labeled: whether
   * asking again can help, and the API's refusal when the failure was one.
   * `stream` marks the failures whose call never ran or broke mid-stream.
   */
  async function summarize(
    vendorSessionId: string,
    model: string,
    scope: conversationv1.SessionCompactScope,
  ): Promise<
    | {
        ok: true;
        summary: string;
        model: string;
        /** Every token every part's call spent (summarizerSpentTokens). */
        spentTokens: number;
        /** The last part's output: the summary itself. */
        outputTokens: number;
        /** The permission mode the live chain last states, in the vendor's spelling. */
        mode: string | undefined;
      }
    | SummarizerFailure
  > {
    const file = transcriptPath(deps.env.configDir, deps.env.cwd, vendorSessionId);
    const context = { vendor_session_id: vendorSessionId, transcript: file, requested_model: model };
    // THE SUMMARY IS OF THE LIVE CONVERSATION: a rolled-back turn still at the
    // transcript's tail is not summarized.
    const read = readLiveConversation(file, rolledBackPromptUuids());
    switch (read.kind) {
      case "no_transcript":
        // The transcript will not appear by asking again (rejected).
        return summarizerFailure(`no transcript exists for vendor session ${JSON.stringify(vendorSessionId)} in this workspace`, "rejected", false);
      case "unreadable":
        // The same transcript reads the same way on the next attempt (rejected).
        return summarizerFailure(`the transcript to summarize could not be read: ${read.detail}`, "rejected", false);
      case "ok":
        break;
    }
    const parts = chunkConversation(renderConversation(read.transcript.chain));
    if (parts.length === 0) return summarizerFailure("the conversation holds nothing to summarize", "rejected", false);
    LOGGER.info(
      { ...context, parts: parts.length, chars: parts.reduce((sum, part) => sum + part.length, 0) },
      "rendered the conversation as text for the headless summarizer",
    );
    let summarySoFar: string | undefined;
    let answeredModel = "";
    let spentTokens = 0;
    let outputTokens = 0;
    for (const [at, text] of parts.entries()) {
      const part = { text, index: at + 1, count: parts.length, ...(summarySoFar === undefined ? {} : { summarySoFar }) };
      const asked = await summarizePart(summarizerPrompt(part, scope), model);
      if (!asked.ok) {
        // WHICH PART FAILED is said only when there were several, so a
        // conversation read in one call states its failure exactly as before.
        return parts.length === 1
          ? asked
          : { ...asked, error: `part ${part.index} of ${part.count}: ${asked.error}` };
      }
      summarySoFar = asked.summary;
      answeredModel = asked.model;
      spentTokens += summarizerSpentTokens(asked.usage);
      outputTokens = asked.usage.outputTokens;
      if (parts.length > 1) {
        LOGGER.info(
          { ...context, part: part.index, parts: part.count, model: asked.model, output_tokens: outputTokens },
          "the headless summarizer folded one part of the conversation into the summary",
        );
      }
    }
    if (summarySoFar === undefined) {
      // INVARIANT: parts is non-empty and every part either answered or returned.
      throw new Error("shim session: the summarizer read every part and holds no summary");
    }
    return {
      ok: true,
      summary: summarySoFar,
      model: answeredModel,
      spentTokens,
      outputTokens,
      mode: chainPermissionMode(read.transcript.chain),
    };
  }

  /**
   * One headless inference call asked PROMPT on MODEL, read to its one result
   * and labeled as {@link summarize} states.
   */
  async function summarizePart(
    prompt: string,
    model: string,
  ): Promise<
    | { ok: true; summary: string; model: string; usage: NormalizedApiUsage }
    | SummarizerFailure
  > {
    const asked = await askSideQuery(
      (queue, abortController) =>
        deps.createInference({ abortController, prompt: queue, ...(model === "" ? {} : { model }) }),
      prompt,
      { ledger: measurements.vendorSpend, cause: conversationv1.VendorCallCause.COMPACTION, nowMs: coldNowMs },
    );
    switch (asked.kind) {
      case "unbuilt":
        // THE CALL THAT COULD NOT BE BUILT meets the same refusal on the next
        // attempt (rejected).
        return summarizerFailure(asked.error, "rejected", true);
      case "broken":
        // A THROW FROM INSIDE THE STREAM is a child or stream that ended
        // (retryable).
        return summarizerFailure(asked.error, "retryable", true);
      case "noResult":
        // A STREAM THAT ENDED WITHOUT A RESULT is a child that went away.
        return summarizerFailure("the summarizing session produced no summary", "retryable", false);
      case "errorResult": {
        // AN ERROR RESULT IS A FAILURE WHATEVER ITS SUBTYPE: reading the
        // vendor's error sentence as a summary would write the error into the
        // transcript as the conversation's compacted context. READ EXACTLY AS
        // THE OPENING'S IS: its status and its words decide whether it can pass.
        const verdict = openingErrorVerdict(asked.status, asked.words);
        return summarizerFailure(
          asked.subtype === "success"
            ? `the summarizing session ended with an error result: ${asked.words}`
            : `the summarizing session ended as ${asked.subtype}`,
          verdict.retry,
          false,
          verdict.apiFailure,
        );
      }
      case "answered":
        break;
    }
    if (asked.text === "") {
      // A result that summarized nothing is the vendor's answer to this
      // conversation, and it will give the same one again (rejected).
      return summarizerFailure("the summarizing session produced no summary", "rejected", false);
    }
    if (asked.model === undefined) {
      // THE VENDOR OPENS EVERY QUERY WITH ITS INIT, before any result, so a
      // summary with no opening before it is a stream that broke the
      // vendor's own order. The summary cannot say on which model it was
      // written, and it fails rather than guess one.
      return summarizerFailure("the summarizing session answered without stating its model", "rejected", false);
    }
    return { ok: true, summary: asked.text, model: asked.model, usage: asked.usage };
  }

  /**
   * THE SUMMARY A RESUME CARRIES (shim.v1.SummarizeConversationCarry):
   * another conversation of this workspace, summarized by the one summarizer,
   * which writes nothing to either transcript. The daemon delivers the answer
   * into the resumed conversation; nothing here touches it.
   */
  async function carrySummary(
    summarizedVendorSessionId: string,
    model: string,
    scope: conversationv1.SessionCompactScope,
  ): Promise<
    | { ok: true; text: string }
    | { ok: false; error: string; retry: VendorStartRetry; apiFailure: conversationv1.ApiRequestFailed | undefined }
  > {
    const context = { summarized_vendor_session_id: summarizedVendorSessionId, requested_model: model, scope };
    LOGGER.info(context, "summarizing another conversation of the workspace on a headless inference call, to carry into this resume");
    const asked = await summarize(summarizedVendorSessionId, model, scope);
    if (!asked.ok) {
      LOGGER.error({ ...context, retry: asked.retry, cause: asked.error }, "the summary this resume carries did not complete");
      return asked;
    }
    LOGGER.info(
      { ...context, model: asked.model, output_tokens: asked.outputTokens, spent_tokens: asked.spentTokens },
      "the summary this resume carries came back",
    );
    return { ok: true, text: asked.summary };
  }

  /**
   * Conclude the open turn with a failure terminal, because the query died.
   *
   * THE `query_died` ARM, carrying the very death the session pushed. The
   * terminal reaches the daemon through the store and the push through
   * WatchSession, with no ordering between them, and a replayed turn has only
   * the terminal: an `execution_error` stand-in here let whichever landed
   * first decide how the turn was drawn. `errors` carries the account. Nothing
   * is written when no turn was open: a session that lost its query between
   * turns has no turn to conclude.
   */
  function writeQueryDeathTerminal(died: conversationv1.SessionQueryDied, detail: string): void {
    for (const ended of turnsOwedAnEnd(`the vendor query died: ${detail}`)) {
      writeQueryDeathTerminalFor(ended, died, detail);
      sends.forget(ended.id.value, `the vendor query died: ${detail}`);
    }
    adopted = undefined;
  }

  /**
   * Every turn the query's death or a teardown ends, in the order their
   * terminals are written: the send slot's, the adopted vendor-started turn
   * (a real turn a consumer is watching, which ends with the query), and last
   * every prompt still waiting to join the send slot's turn, in the order they
   * were sent. Each was accepted and never answered, so each is announced as
   * its own turn -- its prompt row, written only once the terminals ahead of
   * it are -- and ended with the rest. LAZY for that ordering: a join is
   * announced when it is reached.
   */
  function* turnsOwedAnEnd(why: string): Generator<OpenTurn> {
    // A STOPPED TURN STILL OWED ITS STOP RESULT ends first: the query that
    // would carry that result is ending, and the join waiting on it is
    // announced below, after its terminal.
    const stopped = concludeStoppedTurn(why);
    if (stopped !== undefined) {
      LOGGER.info(
        { turn_id: stopped.value, why },
        "concluded a stopped turn as interrupted: the query its stop result would ride is ending",
      );
    }
    if (open !== undefined) yield open;
    if (adopted !== undefined) yield adopted;
    for (let joined = openJoinAsOwnTurn(why); joined !== undefined; joined = openJoinAsOwnTurn(why)) yield joined;
  }

  function writeQueryDeathTerminalFor(ended: OpenTurn, died: conversationv1.SessionQueryDied, detail: string): void {
    if (identity === undefined) return;
    const agentId = identity.agentId;
    const coordinate = `query-died-${ended.id.value}`;
    deps.persistence.write([
      {
        agentId,
        upsertKey: terminalUpsertKey(agentId, coordinate),
        source: {
          vendorUuid: `${coordinate}-${identity.vendorSessionId}`,
          discriminator: "agent_frame.failure.query_died",
        },
        keepalive: ended.keepalive,
        turn: ended.id,
        item: {
          kind: "frame",
          frame: create(conversationv1.AgentFrameSchema, {
            agentId,
            result: {
              case: "failure",
              value: create(conversationv1.AgentFailureSchema, {
                errors: [detail],
                failure: { case: "queryDied", value: died },
              }),
            },
          }),
        },
      },
    ]);
    LOGGER.info(
      { turn_id: ended.id.value, cause: detail },
      "concluded the open turn with a failure terminal after the vendor query died",
    );
  }

  /**
   * Conclude the open turn as INTERRUPTED BY HOST SHUTDOWN, because the session
   * is being torn down under it.
   *
   * EVERY STARTED THING EVENTUALLY GETS A TERMINAL ROW, and a turn is a started
   * thing. Without this a shim that was SIGTERMed or force-killed mid-turn left
   * the turn open in the record forever: nothing else ever writes it, because
   * the vendor's own interrupt terminal arrives after the stream this teardown
   * is closing.
   *
   * `host_shutdown` AND NOT `by_user`: nobody chose this. The distinction is
   * load-bearing for recovery — a user stop is a decision and the conversation
   * waits, while a host shutdown is an accident and the work is expected to be
   * driven again when the host returns — so reporting the accident as a
   * decision tells the user they stopped something they never touched.
   */
  function writeHostShutdownTerminal(reason: string): void {
    for (const ended of turnsOwedAnEnd(`the session is being torn down: ${reason}`)) {
      writeHostShutdownTerminalFor(ended, reason);
      sends.forget(ended.id.value, `the session is being torn down: ${reason}`);
    }
    adopted = undefined;
  }

  function writeHostShutdownTerminalFor(ended: OpenTurn, reason: string): void {
    if (identity === undefined) return;
    const agentId = identity.agentId;
    const coordinate = `host-shutdown-${ended.id.value}`;
    deps.persistence.write([
      {
        agentId,
        upsertKey: terminalUpsertKey(agentId, coordinate),
        source: {
          vendorUuid: `${coordinate}-${identity.vendorSessionId}`,
          discriminator: "agent_frame.success.interrupted.host_shutdown",
        },
        keepalive: ended.keepalive,
        turn: ended.id,
        item: {
          kind: "frame",
          frame: create(conversationv1.AgentFrameSchema, {
            agentId,
            result: {
              case: "success",
              value: create(conversationv1.AgentSuccessSchema, {
                outcome: {
                  case: "interrupted",
                  value: create(conversationv1.AgentInterruptedSchema, {
                    cause: {
                      case: "hostShutdown",
                      value: create(conversationv1.AgentInterruptedByHostShutdownSchema, {}),
                    },
                  }),
                },
              }),
            },
          }),
        },
      },
    ]);
    LOGGER.info(
      { turn_id: ended.id.value, reason },
      "concluded the open turn as interrupted by host shutdown: the session is being torn down under it",
    );
  }

  /**
   * The `context_cut` page line, on the conversation's own book.
   *
   * A CUT THAT APPENDED A BOUNDARY is keyed on that boundary's uuid
   * (contextCutUpsertKey), the one spelling the sidecar's fold of the same
   * record reaches, so the two planes' writes are one store entry and the feed
   * draws one divider (2026-11-11: a cold gate's compaction drew two, because
   * this write was keyed on the instant). A cut with no boundary (a failed
   * compaction) has no record on the file plane, so this write is its only
   * producer and is keyed on the instant.
   */
  function writeContextCut(cut: conversationv1.ContextCut, boundary?: string): void {
    if (identity === undefined) {
      // NEVER DROPPED, only DEFERRED. A row needs the agent id the identity
      // settles, and the cold gate's remediation runs before that — so the cut
      // waits rather than vanishing.
      LOGGER.debug(
        { arm: cut.cut.case ?? "", pending: pendingContextCuts.length + 1 },
        "a context cut was produced before the session had an identity; held until one exists",
      );
      pendingContextCuts.push({ cut, boundary });
      return;
    }
    const agentId = identity.agentId;
    deps.persistence.write([
      updateEntry({
        agentId,
        upsertKey:
          boundary === undefined
            ? terminalUpsertKey(agentId, `context-cut-${deps.nowMs()}`)
            : contextCutUpsertKey(boundary),
        source: {
          vendorUuid: boundary ?? `context-cut-${identity.vendorSessionId}-${deps.nowMs()}`,
          discriminator: `agent_frame.update.context_cut.${cut.cut.case ?? ""}`,
        },
        keepalive: false,
        turn: turnFor(false),
        update: { case: "contextCut", value: cut },
      }),
    ]);
  }

  /**
   * Write a response revision as a page line of the main agent's book. It is
   * no turn's work, so it is stamped with no turn.
   */
  function writeResponseRevision(revision: conversationv1.AgentResponseRevision): void {
    if (identity === undefined) {
      throw new Error("shim session: a response revision was written before the session had an identity");
    }
    const agentId = identity.agentId;
    const atMs = deps.nowMs();
    deps.persistence.write([
      updateEntry({
        agentId,
        upsertKey: terminalUpsertKey(agentId, `response-revision-${atMs}`),
        source: {
          vendorUuid: `response-revision-${identity.vendorSessionId}-${atMs}`,
          discriminator: "agent_frame.update.response_revision",
        },
        keepalive: false,
        turn: undefined,
        update: { case: "responseRevision", value: revision },
      }),
    ]);
  }

  /**
   * The book, read from its newest page back until every unit in `units` has
   * been found or the book's floor is reached.
   *
   * THE NEWEST PAGE IS NOT "WHERE LIVE WORK STARTED". A long session's detached
   * agents can have started thousands of entries ago, and a unit the read never
   * reached was closed as a SHELL run: on 2026-09-23 eight running subagents of
   * the owner's main session were closed with shell terminals and relabelled
   * `bash` in the store. The walk stops as soon as nothing is missing, so the
   * ordinary case still reads one page.
   */
  async function readBookFor(
    agentId: conversationv1.AgentId,
    units: readonly string[],
  ): Promise<conversationv1.HistoryEntryAt[]> {
    const first = await deps.persistence.readFirstPage(agentId, REPAINT, () =>
      knowsAgent(agentId),
    );
    const book = [...first.entries];
    const missing = new Set(units);
    // A UNIT IS FOUND ONCE ITS OWN ROW IS, beyond doubt (`holdsUnitRow`): the
    // row of a run a send resumed shares the send's id and is placed after it,
    // so it is met first, and stopping there left the send unread.
    const mark = (): void => {
      for (const unit of [...missing]) {
        const id = create(conversationv1.AgentActivityIdSchema, { value: unit });
        if (holdsUnitRow(book, id)) missing.delete(unit);
      }
    };
    mark();
    let boundary = first.boundary;
    let pages = 1;
    while (missing.size > 0 && boundary.case === "more") {
      const oldest = book[book.length - 1]?.at;
      if (oldest === undefined) break;
      const older = await deps.persistence.readAgentPage(agentId, oldest);
      if (older.entries.length === 0) break;
      book.push(...older.entries);
      mark();
      boundary = older.boundary;
      pages++;
    }
    LOGGER.debug(
      { agent: agentId.value, pages, entries: book.length, unfound: missing.size },
      "read the book back for the live work it must describe",
    );
    return book;
  }

  /**
   * WHICH AGENT a vendor task locator names, AS THE STORE ANSWERS IT — the one
   * lookup behind all three sites that must name an agent this process cannot:
   * the announcement of a subagent resumed by a send whose spawn this process
   * never saw, the restore that re-announces one, and the book an ask raised by
   * one lands on.
   *
   * THE ANSWER IS HANDED TO THE FOLD whatever it is: a found agent becomes the
   * task's join (so every later message of the task, and every later ask, is
   * named without asking again), and a miss rides the refusal record the fold
   * writes next. This is the ONE record of the lookup itself: INFO when the
   * store named the agent, ERROR when it did not or could not.
   */
  async function agentFromStore(
    vendorTaskId: string,
    site: "announcement" | "restore" | "permission",
  ): Promise<conversationv1.AgentId | undefined> {
    const answer = await deps.persistence.agentByVendorTask(requireIdentity().agentId, vendorTaskId);
    deps.fold.learnTaskAgent(vendorTaskId, answer);
    if (answer.kind === "found") {
      LOGGER.info(
        { task_id: vendorTaskId, agent: answer.agent.value, site },
        "the store named the agent a vendor task is running",
      );
      return answer.agent;
    }
    LOGGER.error(
      { task_id: vendorTaskId, site, detail: describeVendorTaskAnswer(answer) },
      "the store named no agent for a vendor task this process cannot name itself",
    );
    return undefined;
  }

  /**
   * THE CALL A TASK NOTIFICATION SETTLES, as the store's pairing of the task's
   * locator with its agent names it (convert/detached.ts `taskAwaitingCall`).
   *
   * A FORK'S NOTIFICATION MAY BE ITS ORIGIN'S: the vendor resuming a fork
   * reports each background task its parent's records left running as
   * concluded, although the task runs on in the parent (2026-11-28, workspace
   * hash 529f9e3c). So when this conversation's own lineage holds no call, each
   * inherited book is asked in turn, nearest first; a task found there is
   * handed to the fold as an origin's, which writes nothing for it.
   *
   * THE ANSWER IS HANDED TO THE FOLD whatever it is. This is the ONE record of
   * the lookup: INFO when the store named the call, named an origin's agent,
   * or holds none (the fold then refuses the notification at WARN, unsettled),
   * ERROR when the store could not answer.
   */
  async function callFromStore(taskId: string): Promise<void> {
    let answer = await deps.persistence.agentByVendorTask(requireIdentity().agentId, taskId);
    for (const book of answer.kind === "not_found" ? inheritedBooks : []) {
      const inherited = await deps.persistence.agentByVendorTask(book, taskId);
      if (inherited.kind === "found") {
        deps.fold.learnTaskInherited(taskId, book);
        LOGGER.info(
          { task_id: taskId, inherited_book: book.value, agent: inherited.agent.value },
          "the store named an origin conversation's agent for a task notification this fork never spawned; its origin settles it",
        );
        return;
      }
      if (inherited.kind === "failed") {
        answer = inherited;
        break;
      }
    }
    deps.fold.learnTaskCall(taskId, answer);
    if (answer.kind === "failed") {
      LOGGER.error(
        { task_id: taskId, detail: describeVendorTaskAnswer(answer), inherited_books: inheritedBooks.length },
        "the store could not state the originating call of a task notification this process cannot join itself",
      );
      return;
    }
    LOGGER.info(
      { task_id: taskId, answer: describeVendorTaskAnswer(answer), inherited_books: inheritedBooks.length },
      answer.kind === "found"
        ? "the store stated the originating call of a task notification this process cannot join itself"
        : "the store holds no originating call for a task notification this process cannot join itself",
    );
  }

  /**
   * WAIT, IN THE BACKGROUND, for the store to record what a subagent this
   * process never saw spawn was commissioned with (store.v1
   * AwaitAgentByVendorTask), bounded by NESTED_SPAWN_RECORD_BOUND_MS. The
   * answer is handed to the fold, so the run's later frames restate the
   * commission. This is the ONE record of the wait's outcome: INFO when the
   * store answered, ERROR when the bound fired or the store could not answer.
   */
  function awaitCommissionFromStore(vendorTaskId: string): void {
    deps.fold.noteCommissionAwaited(vendorTaskId);
    LOGGER.info(
      { task_id: vendorTaskId, bound_ms: NESTED_SPAWN_RECORD_BOUND_MS },
      "waiting for the store to record a subagent whose spawn this process never saw",
    );
    const recorded = deps.persistence
      .awaitAgentByVendorTask(requireIdentity().agentId, vendorTaskId, NESTED_SPAWN_RECORD_BOUND_MS)
      .then((answer) => {
        deps.fold.learnTaskAgent(vendorTaskId, answer);
        if (answer.kind === "found") {
          LOGGER.info(
            { task_id: vendorTaskId, agent: answer.agent.value },
            "the store recorded the agent and commission of a subagent whose spawn this process never saw",
          );
          return;
        }
        LOGGER.error(
          {
            task_id: vendorTaskId,
            bound_ms: NESTED_SPAWN_RECORD_BOUND_MS,
            measured_ms: NESTED_SPAWN_RECORD_MEASURED_MS,
            detail: describeVendorTaskAnswer(answer),
          },
          "the store did not record a subagent's spawn within its bound; its frames restate no commission",
        );
      });
    inBackground("a subagent's commission read from the store", recorded);
  }

  /**
   * WHAT KIND OF WORK a task is, AS THE STORE'S RECORD HOLDS IT, for a task
   * message the fold cannot type (convert/detached.ts `taskAwaitingKind`).
   *
   * THE ANSWER IS HANDED TO THE FOLD whatever it is: a recorded kind becomes
   * the task's kind, a recorded end makes its notification a re-report, and a
   * miss rides the refusal record the fold may write next. This is the ONE
   * record of the lookup itself: INFO when the store answered (found or not —
   * an unknown task is the fold's to refuse, at ERROR, with this answer in its
   * record), ERROR when the store could not answer, a store fault that is never
   * masked.
   */
  async function kindFromStore(taskId: string, unit: conversationv1.AgentActivityId): Promise<void> {
    const answer = await deps.persistence.detachedWork(unit);
    deps.fold.learnTaskKind(taskId, answer);
    const described = describeDetachedWorkAnswer(answer);
    if (answer.kind === "failed") {
      LOGGER.error(
        { task_id: taskId, activity_id: unit.value, answer: described, detail: answer.detail },
        "the store could not state the kind of a task this process cannot type itself",
      );
      return;
    }
    LOGGER.info(
      { task_id: taskId, activity_id: unit.value, answer: described },
      answer.kind === "found"
        ? "the store stated the work a task this process cannot type itself left as"
        : "the store holds no work for a task this process cannot type itself",
    );
  }

  /**
   * THE RESTORE OF A SUBAGENT RESUMED BY A SEND: live handles whose recorded
   * unit is a `SendMessage` rather than anything describable.
   *
   * A resumed subagent is announced under the send that woke it, so after a
   * bounce the handle's unit in the book is the send and `announceLiveWork`
   * cannot describe it. The send's settle states the vendor's own id for the
   * agent it reached — the locator the store pairs with the agent — and the
   * agent's own spawn unit describes it. Each such handle is announced here or
   * recorded at ERROR (by the lookup, or below for a record that cannot be
   * followed); every handle that is NOT a send is handed back for the
   * caller's own undescribed path.
   */
  async function announceResumedAgents(
    owner: conversationv1.AgentId,
    book: readonly conversationv1.HistoryEntryAt[],
    handles: readonly conversationv1.DetachedWorkId[],
  ): Promise<{ announced: conversationv1.AgentDetachedWork[]; notResumes: conversationv1.DetachedWorkId[] }> {
    const announced: conversationv1.AgentDetachedWork[] = [];
    const notResumes: conversationv1.DetachedWorkId[] = [];
    for (const handle of handles) {
      const recipient = resumedRecipient(book, handle);
      if (recipient.kind === "not_a_send") {
        notResumes.push(handle);
        continue;
      }
      if (recipient.kind === "no_recipient") {
        LOGGER.error(
          { work_id: handle.value, detail: "the send's record states no recipient the vendor resolved" },
          "a live handle is a send whose resumed agent the record cannot name; it cannot be re-announced",
        );
        continue;
      }
      const agent = await agentFromStore(recipient.vendorTaskId, "restore");
      if (agent === undefined) continue;
      // THE SPAWN IS OLDER THAN THE SEND, so the pages read for the handles may
      // stop short of it; the book is walked again for the agent's own unit.
      const described =
        findUnit(book, toolCallActivityId(agent.value)) === undefined
          ? await readBookFor(owner, [agent.value])
          : book;
      const announcement = resumedAgentAnnouncement(described, handle, owner, agent);
      if (announcement === undefined) {
        LOGGER.error(
          { work_id: handle.value, agent: agent.value, detail: "the book holds no describable spawn of the agent" },
          "a resumed subagent the store named cannot be described from its spawn; it cannot be re-announced",
        );
        continue;
      }
      LOGGER.info(
        { work_id: handle.value, agent: agent.value },
        "re-announced a subagent resumed by a send, named by the store and described by its spawn",
      );
      announced.push(announcement);
    }
    return { announced, notResumes };
  }

  /**
   * Whether the record plane ANSWERED "no rows under that agent yet".
   *
   * THE CLASS IS THE MEANING, never "any error". `unknown_agent` is the store
   * reading its registry and telling the truth about a book whose first write
   * has not landed -- an ordinary state for a workspace created seconds ago,
   * which the store itself records at info. A reader that folds it in with a
   * refused socket or a timeout diagnoses a healthy store as unreachable, opens
   * a session fault, and makes the daemon open a health fault over a store that
   * did exactly what it should. Every OTHER kind stays the failure it is.
   */
  function answeredNoBookYet(err: unknown): err is PersistenceError {
    return err instanceof PersistenceError && err.kind === "unknown_agent";
  }

  /**
   * ONE OWNER'S BOOK, read back far enough to hold every run in WORKS, for
   * reconciliation. A book with no rows yet describes nothing and is not a
   * fault; any other failure is recorded and leaves the runs undescribed.
   */
  async function reconciliationBook(
    owner: conversationv1.AgentId,
    works: readonly conversationv1.DetachedWorkId[],
  ): Promise<readonly conversationv1.HistoryEntryAt[]> {
    try {
      return await readBookFor(
        owner,
        works.map((work) => work.value),
      );
    } catch (err) {
      if (answeredNoBookYet(err)) {
        LOGGER.debug(
          { agent: owner.value },
          "the owner's book holds no rows yet, so reconciliation describes live work from an empty book",
        );
      } else {
        // warn: a defect because reconciliation lost access to the durable book it must describe.
        LOGGER.warn(
          { agent: owner.value, cause: err instanceof Error ? err.message : String(err) },
          "the book could not be read for reconciliation; live work cannot be described",
        );
      }
      return [];
    }
  }

  /**
   * THE ANNOUNCEMENTS FOR ONE OWNER'S LIVE HANDLES, described from that
   * owner's BOOK: each handle's recorded start, then a subagent resumed by a
   * send, named by the store and described by its spawn. A handle neither
   * describes is reported as a record-plane loss when OWED says it is owed a
   * description, and otherwise dropped as no live work. `described` and
   * `resumed` are answered apart because a caller may filter only the first.
   */
  async function describeLiveRuns(
    owner: conversationv1.AgentId,
    book: readonly conversationv1.HistoryEntryAt[],
    handles: readonly conversationv1.DetachedWorkId[],
    owed: (handle: conversationv1.DetachedWorkId) => boolean,
  ): Promise<{ described: conversationv1.AgentDetachedWork[]; resumed: conversationv1.AgentDetachedWork[] }> {
    const undescribed: conversationv1.DetachedWorkId[] = [];
    const described = announceLiveWork(
      book,
      handles,
      owner,
      (handle) => {
        if (owed(handle)) undescribed.push(handle);
        else
          LOGGER.info(
            { work: handle.value, owner: owner.value },
            "a record candidate the book cannot describe is not a live shell; it is not re-announced",
          );
      },
      await bashStartsFor(bashUnitsWithoutCommand(book, handles)),
    );
    // A SUBAGENT RESUMED BY A SEND is described from its spawn, named by the
    // store; only what is not a send is the record-plane loss.
    const resumed = await announceResumedAgents(owner, book, undescribed);
    for (const handle of resumed.notResumes) reportUndescribableWork(handle, owner);
    return { described, resumed: resumed.announced };
  }

  /**
   * GetLiveWork reconciliation.
   *
   * RE-ADOPT what the revived vendor process actually has, and WRITE THE
   * CLOSING TERMINAL for what did not survive. The invariant it protects: every
   * started thing eventually gets a terminal row, by observation or by
   * reconciliation.
   *
   * SCOPED TO THIS SESSION. The store is shared by every session on the host,
   * and everything answered here that this vendor does not hold is CLOSED, so
   * the read names this conversation's main agent and gets only its lineage.
   * Unscoped, a session start wrote closing terminals into other sessions'
   * books for work still running there.
   */
  async function reconcile(): Promise<conversationv1.AgentDetachedWork[]> {
    const agentId = requireIdentity().agentId;
    let open;
    try {
      open = await deps.persistence.liveWork(agentId);
      pushes.resolveComponent(LIVE_WORK_COMPONENT, 0);
    } catch (err) {
      pushes.fault(
        sessionFault(
          { kind: "storeUnreachable" },
          LIVE_WORK_COMPONENT,
          `GetLiveWork failed: ${err instanceof Error ? err.message : String(err)}`,
        ),
      );
      return [];
    }
    const closing: PersistEntry[] = [];
    const readopted: conversationv1.AgentDetachedWork[] = [];

    // EACH RUN IS DESCRIBED FROM ITS OWNER'S BOOK. The answer spans the whole
    // lineage, and a run a subagent announced (a shell it backgrounded) has
    // its start in the subagent's book; describing it from the main agent's
    // book found nothing and reported a loss the record never had (2026-10-22,
    // dashboard-game-review-metrics). One book is read per owner.
    for (const { owner, works } of groupRunsByOwner(ownedRunsOf(open))) {
      const book = await reconciliationBook(owner, works);

      // A REVIVED SHIM'S VENDOR IS A NEW CLI PROCESS, and it holds NOTHING from
      // before: the SDK states its background-task level is per process and
      // nothing is emitted at startup, and no capture shows a revived process
      // re-announcing any task. So survival is never asked of the vendor (its
      // `backgroundTasks` MOVES foreground work and answers `false` for work
      // already in the background; it is no observation). It is decided by WHERE
      // THE WORK RAN, from the record (`revivalFate`):
      //
      // - IN THE CLI PROCESS (a subagent's run, a subagent resumed by a send, a
      //   monitor's watch, whose events only the CLI delivered): provably ended
      //   by the replacement, so it is closed here with its lost terminal, in
      //   its owner's book.
      // - BACKED BY ITS OWN OS PROCESS AND SPOOL (a shell): it may still be
      //   running, so the shim NEVER writes its terminal here. It stays live,
      //   re-announced, and its terminal is the sidecar's, read off the spool.
      //
      // Work this process has already seen start under the current query is
      // live by observation and is re-announced whatever its kind.
      const readoptable: conversationv1.DetachedWorkId[] = [];
      for (const work of works) {
        const run = toolCallActivityId(work.value);
        const item = findUnit(book, run);
        if (live.byToolUseId(work.value) !== undefined) {
          readoptable.push(work);
          continue;
        }
        const fate = revivalFate(item, findAnnouncedKind(book, work));
        switch (fate.kind) {
          case "spool":
            LOGGER.debug(
              { work_id: work.value, owner: owner.value, kind: fate.unit },
              "a spool-backed run outlives the CLI process; it stays live and its terminal is the sidecar's",
            );
            readoptable.push(work);
            continue;
          case "unknown":
            // warn: a decision because the record states no kind for this live handle, so it cannot be judged in-process and is left live rather than risk closing a running process.
            LOGGER.warn(
              { work_id: work.value, owner: owner.value, unit: item?.case ?? "" },
              "the record states no kind for this live work; it is left live, since only work that ran in the CLI process may be closed at revival",
            );
            continue;
          case "in_process":
            LOGGER.info(
              { work_id: work.value, owner: owner.value, kind: fate.unit, reason: "the CLI process that ran it was replaced" },
              "closed live work that ran inside the CLI process: the CLI process that ran it was replaced",
            );
            closing.push(await closingInProcessWork(owner, book, run, item));
            continue;
        }
      }
      // RE-ADOPTED WORK IS ANNOUNCED `created`, NEVER `detached`: a daemon that
      // restarted was not there for the original announcement and has no element
      // to continue, so it must be told what the work IS.
      const { described, resumed } = await describeLiveRuns(owner, book, readoptable, () => true);
      readopted.push(...described, ...resumed);
    }

    for (const agent of open.liveAgents) {
      if (agent.value === agentId.value) continue;
      // NAMED BY THE RECORD, so a consumer may address it even though this
      // process never watched it start -- that is what makes an empty book
      // under this id "not written yet" rather than "no such agent".
      announcedAgents.add(agent.value);
      closing.push(closingAgentTerminal(subagentId(agent.value)));
    }
    // EVERY ASK THE RECORD HOLDS OPEN THAT THIS GATE DOES NOT is settled
    // abandoned: only the gate of the process that asked could ever answer it,
    // and that process is gone. A shim that died without a teardown left such
    // an ask standing on every reader's feed, unanswerable (2026-11-11).
    for (const ask of open.openAsks) {
      const askId = openAskId(ask);
      if (gate.pendingAsk(askId) !== undefined) continue;
      LOGGER.info(
        { ask_id: askId, ask_kind: ask.ask.case ?? "", agent_id: ask.agent?.value ?? "" },
        "settled an ask the record holds open as abandoned: the session that asked it is gone",
      );
      closing.push(closingAbandonedAsk(ask, deps.nowMs()));
    }
    if (open.liveWorkflows.length > 0) {
      // warn: a decision because live workflow records cannot be adopted while workflow support is disabled.
      LOGGER.warn(
        { live_workflows: open.liveWorkflows.length },
        "GetLiveWork reports live workflow runs while workflow support is disabled; they are neither adopted nor closed",
      );
    }
    if (closing.length > 0) deps.persistence.write(closing);
    LOGGER.debug(
      { readopted: readopted.length, closed: closing.length },
      "reconciled the store's open obligations against what the vendor still has",
    );
    return readopted;
  }

  // -- keep-alive -----------------------------------------------------------

  /**
   * The cache a starting session's cadence keeps warm: the transcript's last
   * request, or absence when no request stands behind the context the session
   * opens on -- a fresh conversation, a cold-gate clear (a fresh vendor id),
   * or a cold-gate compaction (the context is now its summary, which no
   * transcript request has cached yet).
   */
  function startingCacheAnchor(
    facts: TranscriptFacts | undefined,
    clearedTo: string | undefined,
    compacted: boolean,
  ): { readonly anchor: CacheAnchor | undefined; readonly reason: string } {
    if (facts === undefined) return { anchor: undefined, reason: "a fresh conversation" };
    if (clearedTo !== undefined) return { anchor: undefined, reason: "the conversation was cleared (a cold gate's clear, or a rollback to empty)" };
    if (compacted) return { anchor: undefined, reason: "the cold gate compacted the conversation" };
    if (facts.lastRequestAtMs === 0) return { anchor: undefined, reason: "the transcript states no request instant" };
    return {
      anchor: transcriptCacheAnchor(facts),
      reason: "a resumed conversation, anchored at the transcript's last request",
    };
  }

  /** The session's cadence, not yet started: its beats, its projected lapse, and the work it spares. */
  function newCadence(): KeepaliveCadence {
    return new KeepaliveCadence(
      () => void keepaliveBeat(),
      (lapsesAtMs, contextTokens, lastRequestAtMs, cacheTtlMs) =>
        void pushes.push(
          create(conversationv1.SessionUpdateSchema, {
            update: { case: "cacheLapse", value: sessionCacheLapse(lapsesAtMs, contextTokens, lastRequestAtMs, cacheTtlMs) },
          }),
        ),
      () => live.all(),
      coldNowMs,
      KEEPALIVE_INTERVAL_MS,
      deps.scheduler ?? REAL_SCHEDULER,
    );
  }

  /**
   * A main-thread API response moves the cache's clock: the request behind it
   * read or wrote the cache now. A keep-alive's answer counts as much as a real
   * one's -- refreshing the cache is what it is for.
   */
  function noteCacheRequest(message: SdkMessage): void {
    if (message.type !== "assistant" || spawningCallOfMessage(message) !== undefined) return;
    const request = cacheRequestOf(message as TranscriptLine);
    if (request === undefined) return;
    cadence?.noteRequest(request);
  }

  /**
   * Submit one of the shim's own keep-alive turns, or answer why none went
   * out. The scheduled beat ignores the answer; SendKeepalive reports it.
   */
  async function keepaliveBeat(): Promise<KeepaliveBeatOutcome> {
    if (query === undefined || identity === undefined) return { kind: "noQuery" };
    // THE MAIN AGENT'S SLOT IS TAKEN: a turn is open (a keep-alive's
    // included), a vendor-started turn is running and the cache is warm, a
    // real start owns the slot it is about to open, or a rollback is replacing
    // the query a send would go onto.
    const busy = mainAgentBusy();
    if (busy !== undefined) {
      LOGGER.logVerbose({ outcome: "skipped_busy" }, "keep-alive beat skipped: {busy}", { busy });
      return { kind: "busy", detail: busy };
    }
    // A keep-alive turn's id NEVER reaches the wire: TurnIds are daemon-minted
    // and adopted, and this turn has no daemon behind it. The value exists only
    // so the turn has an identity in this process; its prompt entry is tagged
    // keep-alive, so the writer stores nothing of it.
    const turn = create(conversationv1.TurnIdSchema, {
      value: `keepalive-${deps.nowMs()}-${process.pid}`,
    });
    keepaliveCount += 1;
    const said = textSaid(keepalivePromptText(keepaliveCount));
    const beat: OpenTurn = { id: turn, keepalive: true, startedAtMs: deps.nowMs(), spendCause: conversationv1.VendorCallCause.KEEPALIVE };
    setOpen(beat);
    // THE SCOPE OPENS BEFORE THE SEND, so the vendor cannot answer a send the
    // shim does not yet recognize as its own.
    keepaliveScope.begin(newUuid(), turn.value);
    try {
      const prompt = buildPrompt(
        turn,
        identity.agentId,
        said,
        conversationv1.PromptOrigin.UNSPECIFIED,
      );
      deps.persistence.write([promptEntry(prompt, identity.agentId, true)]);
      await submit(said, beat);
      LOGGER.debug(
        { turn: turn.value, outcome: "keepalive_submitted" },
        "submitted one of the shim's own keep-alive prompts; nothing of its turn is stored or served",
      );
      pushes.resolveComponent(KEEPALIVE_COMPONENT, 0);
      return { kind: "sent" };
    } catch (err) {
      const detail = err instanceof Error ? err.message : String(err);
      if (open === beat) setOpen(undefined);
      sends.forget(turn.value, "the keep-alive could not be submitted");
      keepaliveScope.abandon(`the keep-alive could not be submitted: ${detail}`);
      pushes.fault(sessionFault({ kind: "keepaliveFailed" }, KEEPALIVE_COMPONENT, detail));
      return { kind: "failed", detail };
    }
  }

  /** Deliver the network-resume prompt as the main agent's next turn ({@link deliverShimPrompt}). */
  async function deliverNetworkResume(text: string): Promise<ResumeDelivery> {
    return deliverShimPrompt(text, NETWORK_RESUME_SOURCE);
  }

  /**
   * Deliver a prompt the SHIM authored as the main agent's next turn.
   *
   * ONLY ON AN IDLE MAIN AGENT: a turn in either slot (a keep-alive's
   * included) or a `StartTurn` being processed answers `busy`, and the loop
   * asks again on its next beat.
   *
   * THE TURN IS ANNOUNCED AS ADOPTED ({@link writeAdoptedPrompt}), as a turn
   * the vendor starts on its own is: a shim-minted id and a
   * `PromptOrigin.VENDOR_STARTED` row, because a turn id is the daemon's to
   * mint and this turn has no daemon behind it. But it is the SHIM'S OWN SEND,
   * so it takes the send slot and carries a client uuid like every send
   * (ruled 2026-09-28): its reply is matched by the vendor's echo of that
   * uuid, never by arriving next. A `StartTurn` arriving while it holds the
   * slot waits for it inside the shim, exactly as one behind the keep-alive
   * does (engine/turn.ts), rather than being refused.
   *
   * THE KEEP-ALIVE ROLLBACK IS OWED FIRST, as it is before any real prompt:
   * the prompt must not build on keep-alive context.
   */
  async function deliverShimPrompt(text: string, source: ShimPromptSource): Promise<ShimPromptDelivery> {
    if (standingDown) return { kind: "unavailable", detail: "the session is standing down" };
    if (identity === undefined || query === undefined || prompts === undefined) {
      return { kind: "unavailable", detail: "no vendor query is accepting prompts" };
    }
    const busy = mainAgentBusy();
    if (busy !== undefined) return { kind: "busy", detail: busy };
    const turn = mintAdoptedTurn(source.spendCause);
    const uuid = promptUuid(turn.id.value);
    await yieldObligation(textSaid(text), false, uuid);
    // THE ROLLBACK AWAITED. A `StartTurn` that arrived meanwhile owns the next
    // turn; the prompt waits for the next beat rather than riding into it.
    const busyAfter = mainAgentBusy();
    if (busyAfter !== undefined) return { kind: "busy", detail: busyAfter };
    const queue = prompts;
    if (queue === undefined) {
      return { kind: "unavailable", detail: "the keep-alive rollback left no vendor query accepting prompts" };
    }
    setOpen(turn);
    cadence?.pause();
    writeAdoptedPrompt(turn, source.cause, source.firstMessage);
    try {
      pushSend(queue, text, { uuid, turnId: turn.id.value, keepalive: false });
    } catch (err) {
      // THE TURN LEAVES THE SLOT WITH THE PUSH THAT FAILED: nothing will ever
      // end it, and a slot held by it would hold every StartTurn behind it.
      releaseTurn(turn);
      LOGGER.error(
        { turn_id: turn.id.value, prompt: source.label, cause: err instanceof Error ? err.message : String(err) },
        "the vendor refused the shim's own prompt; the adopted turn is released",
      );
      throw err;
    }
    LOGGER.info(
      { turn_id: turn.id.value, client_uuid: uuid, prompt: source.label, characters: text.length },
      "submitted the shim's own prompt; the main agent answers it in an adopted turn",
    );
    return { kind: "delivered", turnId: turn.id.value };
  }

  /** Why the main agent cannot take a prompt now, or absence when it is idle. */
  function mainAgentBusy(): string | undefined {
    if (open !== undefined) return open.keepalive ? "a keep-alive turn is open" : `turn ${open.id.value} is open`;
    if (adopted !== undefined) return `the vendor-started turn ${adopted.id.value} is running`;
    if (turns.startInFlight()) return "a StartTurn is being processed";
    if (rollingBack) return "a rollback is in progress";
    return undefined;
  }

  // -- the SessionContext the turn verbs run against ------------------------

  const context: SessionContext = {
    persistence: deps.persistence,
    gate,
    live,
    foreground,
    noteUserDetach: (toolUseId) => deps.fold.noteUserDetach(toolUseId),
    retireUserDetach: (toolUseId, why) => deps.fold.retireUserDetach(toolUseId, why),
    identity: () => identity,
    query: () => query,
    nowMs: deps.nowMs,
    openTurn: () => open,
    adoptedTurn: () => adopted,
    shimTurnEnded,
    keepaliveYieldBudgetMs: deps.keepaliveYieldBudgetMs ?? KEEPALIVE_YIELD_BUDGET_MS,
    submit,
    setOpenTurn: (turn) => {
      if (!turn.keepalive) {
        retireStopCommand("a real turn opened");
        stopConcluded.clear();
        failedCompactionError = undefined;
        vendorErrorRetry.promptSubmitted(turn.id.value);
      }
      setOpen(turn);
      cadence?.pause();
    },
    releaseTurn,
    joinRunningTurn,
    askOpen: () => gate.askOpen,
    // A READ, NOT A SEND: the uuid is derived directly, so the `promptUuid`
    // seam goes on observing exactly the uuids the engine sends under.
    promptRecorded: (turnId) => transcriptIndexOf(requireIdentity().vendorSessionId).holds(promptVendorUuid(turnId)),
    stopIssued: (turn) => {
      armStopBound(turn.id);
    },
    noteStopCommand: (turn, command) => {
      stopCommand = { turn, command };
      LOGGER.debug(
        { turn_id: turn.value, command: command?.command.case ?? "unstated" },
        "holding the stop's command for the stopped turn's terminal",
      );
    },
    watcherOpened: (agent, page) => {
      let settle: () => void = () => undefined;
      const entry: OpenWatcher = {
        agent,
        page,
        ended: new Promise<void>((resolve) => {
          settle = resolve;
        }),
      };
      watchers.add(entry);
      return () => {
        watchers.delete(entry);
        settle();
      };
    },
    knowsAgent: (agent) => knowsAgent(agent),
    concludeStoppedRuns: (entries) => {
      concludeStoppedRuns(entries);
    },
    shellRunStart: (work) => shellRunStarts.get(work),
    bashWatcherOpened: (work) => {
      let settle: () => void = () => undefined;
      const entry: OpenBashWatcher = {
        work,
        ended: new Promise<void>((resolve) => {
          settle = resolve;
        }),
      };
      bashWatchers.add(entry);
      return () => {
        bashWatchers.delete(entry);
        settle();
      };
    },
  };
  const turns = new TurnEngine(context);

  // -- the remaining session verbs ------------------------------------------

  async function setSessionModel(
    request: shimv1.SetSessionModelRequest,
  ): Promise<shimv1.SetSessionModelResponse> {
    if (!started || identity === undefined) {
      return setSessionModelRefused({ kind: "noSession" }, "no session has been started on this shim");
    }
    const model = request.model;
    if (model === undefined) throw new Error("shim session: SetSessionModel reached the engine with no model");
    // A ROW'S RESOLVED MODEL NAMES THE ROW TOO. A session that came up with
    // no model chosen records the id it runs as (`claude-opus-5-5`), not the
    // alias the catalog lists it under (`opus`), and a merge's handback
    // restores exactly that record; matching the alias alone refused every
    // such restore and stranded the prompts held behind it (2026-12-05).
    if (modelCatalog.length > 0 && catalogOption(modelCatalog, model.name) === undefined) {
      return setSessionModelRefused(
        { kind: "modelNotInCatalog" },
        `${JSON.stringify(model.name)} is not in this session's model catalog`,
      );
    }
    // A MODEL SWITCH IS A COLD CACHE — the cache is per model — so the refusal
    // is immediate and above the caller's own threshold, not a warning after.
    const facts = readTranscriptFacts(
      transcriptPath(deps.env.configDir, deps.env.cwd, identity.vendorSessionId),
    );
    if (
      facts !== undefined &&
      model.name !== effectiveModel &&
      BigInt(facts.contextTokens) > request.coldThresholdTokens &&
      request.coldRemediation === undefined &&
      // THE FLOOR APPLIES HERE TOO, under the caller's own threshold: the
      // owner ruled the gate off below it for a model change as much as for a
      // lapse, so a caller asking for a threshold of 0 still gets a small
      // switch through rather than a refusal.
      !underColdGateFloor(facts, coldNowMs(), "model_switch")
    ) {
      LOGGER.debug(
        { model: model.name, context_tokens: facts.contextTokens },
        "refused SetSessionModel because switching models crosses the caller's cold-cache threshold",
      );
      return setSessionModelRefused(
        { kind: "cold", cold: sessionCold(facts, "model_switch", model.name) },
        `switching to ${model.name} discards a ${facts.contextTokens}-token warm cache`,
      );
    }
    const running = open ?? adopted;
    if (running !== undefined) {
      // ONE MODEL PER TURN, a deliberate departure from the SDK's mid-turn
      // setModel: a turn that changed model halfway would have two models'
      // pricing and two models' behavior in one answer.
      //
      // AND THE CALL DOES NOT RESOLVE UNTIL IT HAS. Answering now would tell
      // the caller the model is in effect while the running turn is still
      // answering on the old one -- so the next turn-end's own
      // `context_usage.model` would contradict the ack it already had. The
      // response waits for the boundary that makes it true.
      LOGGER.debug({ model: model.name, turn_id: running.id.value }, "model change accepted; it resolves at the turn boundary");
      // A second SetSessionModel during one turn REPLACES the first, and the
      // first caller is told so rather than left holding a promise nothing
      // will ever settle.
      return pendingModel.wait(
        model,
        setSessionModelRefused(
          { kind: "vendorRefused" },
          "a later SetSessionModel replaced this one before the turn ended",
        ),
      );
    }
    try {
      await applyModel(model);
    } catch (err) {
      return setSessionModelRefused(
        { kind: "vendorRefused" },
        err instanceof Error ? err.message : String(err),
      );
    }
    return create(shimv1.SetSessionModelResponseSchema, {
      result: {
        case: "success",
        value: create(shimv1.SetSessionModelSuccessSchema, {
          modelChanged: create(conversationv1.SessionModelChangedSchema, { effectiveModel: model }),
        }),
      },
    });
  }

  /**
   * Whether the model in effect refuses `effort`, judged from the catalog the
   * vendor served. UNDEFINED when the catalog states nothing about that model
   * — no row, or a row with no capability block — because then nothing here
   * may guess either way, and the vendor's own answer decides.
   */
  function effortRefusal(effort: conversationv1.AgentEffortLevel): string | undefined {
    const option = catalogOption(modelCatalog, effectiveModel);
    const support = option?.capabilities?.effortSupport;
    switch (support?.case) {
      case "effortUnsupported":
        return `${JSON.stringify(effectiveModel)} takes no effort level`;
      case "effortSupported":
        return support.value.levels.includes(effort)
          ? undefined
          : `${JSON.stringify(effectiveModel)} does not accept effort ${conversationv1.AgentEffortLevel[effort]}`;
      default:
        return undefined;
    }
  }

  async function setSessionEffort(
    request: shimv1.SetSessionEffortRequest,
  ): Promise<shimv1.SetSessionEffortResponse> {
    if (!started || query === undefined) {
      return setSessionEffortRefused({ kind: "noSession" }, "no session has been started on this shim");
    }
    const effort = request.effort;
    const refusal = effortRefusal(effort);
    if (refusal !== undefined) {
      LOGGER.info({ effort: conversationv1.AgentEffortLevel[effort], model: effectiveModel }, "refused SetSessionEffort because the model in effect does not accept the level");
      return setSessionEffortRefused({ kind: "notSupported" }, refusal);
    }
    const running = open ?? adopted;
    if (running !== undefined) {
      // ONE EFFORT PER TURN, and the call resolves only once the boundary that
      // makes it true has passed — SetSessionModel's rule, for its reason.
      LOGGER.debug(
        { effort: conversationv1.AgentEffortLevel[effort], turn_id: running.id.value },
        "effort change accepted; it resolves at the turn boundary",
      );
      return pendingEffort.wait(
        effort,
        setSessionEffortRefused(
          { kind: "vendorRefused" },
          "a later SetSessionEffort replaced this one before the turn ended",
        ),
      );
    }
    return effortApplied(effort);
  }

  async function setSessionPermissionMode(
    request: shimv1.SetSessionPermissionModeRequest,
  ): Promise<shimv1.SetSessionPermissionModeResponse> {
    const active = query;
    if (!started || active === undefined) {
      return setSessionPermissionModeRefused(
        { kind: "noSession" },
        "no session has been started on this shim",
      );
    }
    const mode = request.permissionMode;
    if (mode === undefined) {
      throw new Error("shim session: SetSessionPermissionMode reached the engine with no mode");
    }
    try {
      await active.setPermissionMode(toVendorPermissionMode(mode));
    } catch (err) {
      return setSessionPermissionModeRefused(
        { kind: "vendorRefused" },
        err instanceof Error ? err.message : String(err),
      );
    }
    permissionMode = mode;
    pushPermissionMode();
    LOGGER.debug({ permission_mode: mode.mode.case ?? "" }, "changed the session permission mode");
    return create(shimv1.SetSessionPermissionModeResponseSchema, {
      result: { case: "success", value: create(shimv1.SetSessionPermissionModeSuccessSchema, {}) },
    });
  }

  /**
   * Put the session's Remote Control bridge in the requested state
   * (shim.v1.SetSessionRemoteControl), on the live query now and on every
   * vendor process the session opens from here on (`startQuery`).
   *
   * THE VENDOR PROCESS IS ALREADY UP. StartSession opens the session's query
   * at once and proves it live on a control round-trip, and the vendor answers
   * control requests before any first turn, so a bridged session is reachable
   * from claude.ai with no prompt sent here. The one session with no query is
   * one whose query died, which nothing in this process restarts: it has no
   * session to bridge.
   */
  /**
   * StartSession as the daemon calls it: an ordinary start, which waits out any
   * other start still in flight ({@link startSession}).
   */
  async function startSessionAsked(request: shimv1.StartSessionRequest): Promise<shimv1.StartSessionResponse> {
    return startSession(request);
  }

  async function setSessionRemoteControl(
    request: shimv1.SetSessionRemoteControlRequest,
  ): Promise<shimv1.SetSessionRemoteControlResponse> {
    if (!started || identity === undefined) {
      return setSessionRemoteControlRefused({ kind: "noSession" }, "no session has been started on this shim");
    }
    const active = query;
    if (active === undefined) {
      LOGGER.info(
        { enabled: request.enabled },
        "refused SetSessionRemoteControl: the session's vendor query is gone, and nothing in this process restarts it",
      );
      return setSessionRemoteControlRefused(
        { kind: "noSession" },
        "the session's vendor query is gone, and nothing in this process restarts it",
      );
    }
    const outcome = await remoteControl.set(active, {
      enabled: request.enabled,
      name: request.name,
      ...(request.reattachBridgeSessionId === undefined ? {} : { reattachBridgeSessionId: request.reattachBridgeSessionId }),
    });
    // A STATE THE VENDOR TOOK SETTLES WHAT WAS OWED: the bridge is in force
    // or turned off, so nothing is asked again once the network returns.
    if (outcome.kind !== "refused") bridgeOwedToNetwork = undefined;
    switch (outcome.kind) {
      case "on":
        pushes.resolveComponent(REMOTE_CONTROL_COMPONENT, 0);
        return setSessionRemoteControlSucceeded({ enabled: true, bridgeSessionId: outcome.bridgeSessionId });
      case "off":
        pushes.resolveComponent(REMOTE_CONTROL_COMPONENT, 0);
        return setSessionRemoteControlSucceeded({ enabled: false });
      case "refused":
        return setSessionRemoteControlRefused({ kind: "vendorRefused" }, outcome.detail);
    }
  }

  /**
   * Turn the vendor's own compaction of a full context on or off
   * (shim.v1.SetSessionAutoCompaction). APPLIED AT ONCE, never deferred to
   * the turn's end as an effort change is: the vendor takes a flag setting
   * between its requests. The setting is recorded as the session's FIRST, so
   * every vendor process opened from here on starts under it (`openQuery`),
   * then merged into the live query's flag layer.
   */
  async function setSessionAutoCompaction(
    request: shimv1.SetSessionAutoCompactionRequest,
  ): Promise<shimv1.SetSessionAutoCompactionResponse> {
    if (!started) {
      return setSessionAutoCompactionRefused({ kind: "noSession" }, "no session has been started on this shim");
    }
    if (request.autoCompaction === undefined) {
      // The validator refuses an unset setting before the engine is reached.
      throw new Error("shim session: SetSessionAutoCompaction reached the engine with no setting");
    }
    const asked = autoCompactionFromProto(request.autoCompaction);
    autoCompaction = asked;
    const active = query;
    if (active === undefined) {
      LOGGER.info(
        { auto_compaction: asked },
        "SetSessionAutoCompaction found no live vendor query; the setting is recorded for the next one the session opens",
      );
      return setSessionAutoCompactionRefused(
        { kind: "noSession" },
        "the session's vendor query is gone; the setting holds for the next vendor process the session opens",
      );
    }
    try {
      await active.applyFlagSettings({ autoCompactEnabled: asked === "on" });
    } catch (err) {
      const detail = err instanceof Error ? err.message : String(err);
      LOGGER.info({ auto_compaction: asked, cause: detail }, "the vendor refused the auto-compaction change");
      return setSessionAutoCompactionRefused({ kind: "vendorRefused" }, detail);
    }
    LOGGER.info({ auto_compaction: asked }, "changed the session's auto-compaction");
    return setSessionAutoCompactionSucceeded(autoCompactionToProto(asked));
  }

  /**
   * The pre-hibernation directive.
   *
   * IT STOPS THE SHIM AND THAT IS ALL IT DOES (owner's ruling, 2026-09-20).
   * Hibernation is a MEMORY measure: the daemon stands an idle shim down to
   * free what it holds, and a session revived later pays for its own context
   * through the cold gate, which is the gate that exists to judge exactly
   * that. So this directive never compacts, and it is single-phase again —
   * it acks, or it names why it cannot.
   *
   * THE COMPACTION THIS USED TO RUN IS GONE. It was a real vendor summary
   * turn standing between the sweep and the stand-down, and it bought a
   * two-phase answer, a durable per-transcript mark and a retry loop to pay
   * for it. Nothing about freeing the shim's memory needed a rewritten
   * transcript.
   *
   * THE TWO GUARDS STAY, because both are still true of a stand-down: there
   * is nothing to stand down without a session, and standing one down under
   * a live turn would kill the turn.
   */
  /**
   * Send one keep-alive now, leaving the cadence as it is
   * (shim.v1.SendKeepalive). The cadence judges first, by the guards its own
   * beat honors; the beat then answers whether it went out. Its answer
   * re-anchors the cache, and a held cadence restates the projected lapse on
   * the session stream.
   */
  async function sendKeepalive(request: shimv1.SendKeepaliveRequest): Promise<shimv1.SendKeepaliveResponse> {
    if (request.parked !== undefined) return sendParkedKeepalive(request.parked);
    // A SESSION WHOSE VENDOR QUERY ENDED has nothing to send a keep-alive on,
    // and no cache this process can keep: it answers as no session.
    if (!started || identity === undefined || cadence === undefined || query === undefined) {
      LOGGER.info({ started, query: query !== undefined }, "refused SendKeepalive: no session is open");
      return sendKeepaliveNoSession();
    }
    const refusal = cadence.askedBeat();
    if (refusal !== undefined) return skippedKeepalive(refusal);
    const outcome = await keepaliveBeat();
    switch (outcome.kind) {
      case "sent":
        LOGGER.info({ outcome: "sent" }, "sent the keep-alive SendKeepalive asked for");
        return sendKeepaliveSent();
      case "busy":
        return skippedKeepalive({ kind: "busy", detail: outcome.detail });
      case "noQuery":
        throw new Error("SendKeepalive's beat found no vendor query after the guard above found one");
      case "failed":
        // THE BEAT RAISED ITS OWN STANDING FAULT (keepaliveFailed); the answer
        // carries the failure to the daemon, which records it.
        return sendKeepaliveSubmitFailed(outcome.detail);
    }
  }

  /**
   * Make the scheduled vendor-error retry at once
   * (shim.v1.RetryVendorErrorNow). The chain judges whether one is due; the
   * new schedule follows on the session stream.
   */
  async function retryVendorErrorNow(): Promise<shimv1.RetryVendorErrorNowResponse> {
    return retryVendorErrorNowResponse(await vendorErrorRetry.retryNow());
  }

  /**
   * This machine's network changed (shim.v1.NetworkChanged): whatever waits
   * on the API is probed now. A probe needs no vendor, so it does not wait
   * for a rollback's restart to settle.
   */
  function networkChanged(): shimv1.NetworkChangedResponse {
    return networkChangedResponse(networkResume.networkChanged());
  }

  /** The skipped answer, recorded once at INFO with its reason. */
  /**
   * Keep a PARKED conversation of this workspace warm, on a query of its own
   * beside the session (engine/parked-keepalive.ts). It needs the session
   * started, for the workspace name every query's system prompt carries, and
   * nothing else of it: the session's turn slot, anchor and identity are
   * never touched.
   */
  const PARKED_BEAT_TOOL_REFUSAL = "a keep-alive takes no tools";

  /** How many parked keep-alives are out: a Hibernate waits for none. */
  let parkedBeatsInFlight = 0;

  async function sendParkedKeepalive(parked: shimv1.SendKeepaliveParked): Promise<shimv1.SendKeepaliveResponse> {
    if (!started) {
      LOGGER.info({ vendor_session_id: parked.vendorSessionId }, "refused a parked SendKeepalive: no session is open");
      return sendKeepaliveNoSession();
    }
    parkedBeatsInFlight += 1;
    const outcome = await beatParkedConversation(
      {
        configDir: deps.env.configDir,
        cwd: deps.env.cwd,
        nowMs: deps.nowMs,
        spend: measurements.vendorSpend,
        sessionPermissionMode: () => toVendorPermissionMode(permissionMode),
        createQuery: (spec) =>
          openQuery({
            profile: spec.profile,
            binding: { kind: "resume", resumeSessionId: spec.vendorSessionId },
            workspaceName: requireWorkspaceName(),
            ...(spec.resumeSessionAt === undefined ? {} : { resumeSessionAt: spec.resumeSessionAt }),
            ...(spec.model === undefined ? {} : { model: spec.model }),
            permissionMode: spec.permissionMode,
            // REFUSED TWICE OVER: the vendor asks no gate for a call its mode
            // allows by itself, and the hook is asked for every call.
            refuseTools: PARKED_BEAT_TOOL_REFUSAL,
            canUseTool: () => Promise.resolve(denyResult(PARKED_BEAT_TOOL_REFUSAL)),
            abortController: spec.abortController,
            prompt: spec.prompt,
          }),
      },
      parked,
    ).finally(() => {
      parkedBeatsInFlight -= 1;
    });
    switch (outcome.kind) {
      case "sent":
        return sendKeepaliveSent();
      case "lapsed":
        return sendKeepaliveSkipped({ kind: "cacheLapsed", lapsedAtMs: outcome.lapsedAtMs });
      case "failed":
        return sendKeepaliveSubmitFailed(outcome.detail);
    }
  }

  function skippedKeepalive(reason: AskedBeatRefusal | SendKeepaliveSkipReason): shimv1.SendKeepaliveResponse {
    const skip: SendKeepaliveSkipReason =
      reason.kind === "turnInFlight" ? { kind: "busy", detail: "a turn is in flight" } : reason;
    LOGGER.info({ outcome: "skipped", ...skip }, "SendKeepalive sent no keep-alive");
    return sendKeepaliveSkipped(skip);
  }

  async function hibernate(): Promise<shimv1.HibernateResponse> {
    if (!started || identity === undefined) {
      return hibernateRefused({ kind: "noSession" });
    }
    // A keep-alive is not a turn in flight to the daemon (see servedOpenTurn):
    // standing the shim down under one ends housekeeping, never anyone's work.
    if (servedOpenTurn() !== undefined) {
      return hibernateRefused({ kind: "turnInFlight" });
    }
    // NOR UNDER A PARKED CONVERSATION'S KEEP-ALIVE: its query is this
    // process's child, and a stand-down now would cut the beat off before the
    // vendor answers it, leaving the parked cache to lapse.
    if (parkedBeatsInFlight > 0) {
      LOGGER.info({ parked_beats_in_flight: parkedBeatsInFlight }, "refused Hibernate: a parked conversation's keep-alive is out");
      return hibernateRefused({ kind: "turnInFlight" });
    }
    // NOR OVER ANY OTHER LIVE WORK. The daemon stands an acked shim down with
    // an unforced KillSession, so the ack is KillSession's own judgement
    // (standDownBlockers): an ack over a live detached item was refused by the
    // KillSession sent right after it (2026-11-28T01:39:15Z).
    const blockers = standDownBlockers();
    if (blockers.busy) {
      LOGGER.info(standDownBlockerFields(blockers), "refused Hibernate because the session is live");
      return hibernateRefused({ kind: "live", live: sessionLive() });
    }
    LOGGER.info(
      { vendor_session_id: identity.vendorSessionId },
      "hibernated: nothing is in flight, so the daemon may stand this shim down; the transcript is left exactly as it stands",
    );
    return hibernateAcked();
  }

  /**
   * The session's opening, RE-STATED for a watch that just attached.
   *
   * Identity, runtime, model, mode and catalog are the ORIGINAL facts: they are
   * fixed for the session, which is why an opening states them at all. The live
   * membership is NOT — a daemon adopting a running shim needs what is live NOW,
   * not what was live when the session opened — so `turn_in_flight` and
   * `live_work` are recomputed here.
   *
   * `created`-origin, exactly as the reconciliation at StartSession announces
   * re-adopted work: a consumer that was never there for the original
   * announcement has no element to continue and must be told what the work IS.
   *
   * UNSET before StartSession, which is the one state with nothing to re-state.
   */
  async function reannounceStart(): Promise<conversationv1.SessionStarted | undefined> {
    if (announcedStart === undefined) return undefined;
    if (identity === undefined) {
      throw new Error("shim session: a started session holds no identity to re-announce");
    }
    return create(conversationv1.SessionStartedSchema, {
      // THE RESUME HANDLE IN FORCE NOW, not the one the start answered: the
      // field is what a later resume names, and a rotation since the start (a
      // /clear) left the start's id naming a conversation nobody continues. A
      // daemon that adopted this shim after the rotation would otherwise
      // resume the wrong one (2026-09-30: a restart came up FRESH).
      vendorSessionId: identity.vendorSessionId,
      ...(announcedStart.runtime === undefined ? {} : { runtime: announcedStart.runtime }),
      ...(announcedStart.effectiveModel === undefined
        ? {}
        : { effectiveModel: announcedStart.effectiveModel }),
      // THE MODE IN FORCE NOW, not the start's: a daemon records what it
      // reads here and states it at the next resume.
      permissionMode,
      modelCatalog: announcedStart.modelCatalog,
      ...servedTurnInFlight(),
      turnsWaiting: servedTurnsWaiting(),
      turnsJoining: servedTurnsJoining(),
      liveWork: await announceLiveWorkNow(),
      // EVERY ASK BLOCKING THE VENDOR, so a daemon attaching while the user is
      // being asked stands the gate it never saw open, rather than drawing the
      // turn in flight as working while a card waits on the user.
      openAsks: gate.openAsks(),
      // EVERY ITEM OF THE MAIN AGENT'S TURN IN FLIGHT STILL RUNNING, so an
      // attaching daemon reads a running tool call as the work it is, not as
      // the vendor gone silent.
      openActivity: openActivity.open(servedOpenTurn()?.id.value),
      vendorActivity: vendorActivity(),
      mainAgent: identity.agentId,
      contract: conversationv1.SessionContract.RESPONSE_WAIT_LEVEL,
    });
  }

  /**
   * Every detached item live RIGHT NOW, described from the record.
   *
   * A READ AND NOTHING ELSE. The StartSession reconciliation writes terminals
   * for work the vendor no longer holds; re-announcing must never do that — a
   * daemon attaching is not a reason to close anybody's run — so this shares
   * only the pure description step with it.
   *
   * THE STORE'S LIVE SET IS THE ANSWER, not the in-memory table: work this
   * process re-adopted at StartSession was never seen to START here, so the
   * table does not hold it, and a re-announcement built from the table alone
   * would tell an adopting daemon that a running shell does not exist.
   */
  async function announceLiveWorkNow(): Promise<conversationv1.AgentDetachedWork[]> {
    try {
      // SCOPED, like every live-work read: this session's lineage only.
      const agentId = requireIdentity().agentId;
      // THE LEVEL, NOT THE RECORD, says which subagent or monitor is live:
      // the record's open obligations were settled against the vendor
      // process when the session started (reconcile), and reading membership
      // back out of them is what let finished work re-announce itself as live
      // after a handover (2026-10-07).
      const open = await deps.persistence.liveWork(agentId);
      // THE READ ANSWERING IS THE RECOVERY, whatever it answered. An empty set
      // is as much proof the store is reading again as a full one, and
      // resolving only on the non-empty path is why the owner's fault outlived
      // a store that had been healthy for hours.
      pushes.resolveComponent(LIVE_WORK_COMPONENT, 0);
      // THE MEMBERSHIP: the level's items, the shells this process's own
      // table holds running, and the SHELLS the record holds open -- a
      // shell's liveness is the record's until the sidecar writes its end. A
      // record candidate that turns out not to be a shell is no claim about
      // liveness, so it is described and dropped.
      //
      // THE TABLE'S SHELLS ARE OWED A DESCRIPTION like the level's items: the
      // stand-down refusal counts them (killSession), so a re-announcement
      // without them told an adopting daemon the workspace was free while
      // the shim refused to stand down over a running shell (2026-10-14,
      // cpu-orphaned-test-processes).
      const levelIds = live.workIds(levelEntries());
      const tableShellIds = live.workIds(tableShellEntries());
      const owed = [...levelIds, ...tableShellIds];
      const inLevel = new Set(owed.map((id) => id.value));
      // EACH HANDLE IS DESCRIBED FROM ITS OWNER'S BOOK. The record names the
      // owner of every run it holds open, a subagent's included; a handle only
      // this process holds, which the record does not name, is the main
      // agent's.
      const recorded = ownedRunsOf(open);
      const recordedOwner = new Map(recorded.map((run) => [run.work.value, run.owner]));
      const fromRecord = recorded.filter((run) => !inLevel.has(run.work.value));
      const handles: OwnedRun[] = [
        ...owed.map((work) => ({ work, owner: recordedOwner.get(work.value) ?? agentId })),
        ...fromRecord,
      ];
      LOGGER.info(
        {
          level_items: levelIds.map((id) => id.value),
          table_shells: tableShellIds.map((id) => id.value),
          record_only: fromRecord.map((run) => run.work.value),
        },
        "gathered the live membership to re-announce to a new watch",
      );
      if (handles.length === 0) return [];
      const announcements: conversationv1.AgentDetachedWork[] = [];
      for (const { owner, works } of groupRunsByOwner(handles)) {
        // READ, NOT WATCH: the one-shot verb, so no watch token is minted for a
        // tail this description never stands.
        const book = await readBookFor(
          owner,
          works.map((work) => work.value),
        );
        // ONLY A LEVEL ITEM IS OWED A DESCRIPTION: a record candidate the book
        // cannot describe is not known to be a shell, so it is not live.
        const { described, resumed } = await describeLiveRuns(owner, book, works, (handle) => inLevel.has(handle.value));
        announcements.push(
          ...described.filter((work) => inLevel.has(work.work?.value ?? "") || work.kind?.kind.case === "bash"),
          ...resumed,
        );
      }
      return announcements;
    } catch (err) {
      // NO BOOK YET IS NOT AN UNREACHABLE STORE. A workspace created moments
      // ago has written no row, so the store answers `unknown_agent` -- its
      // ordinary answer, which it logs at info. The live membership of a
      // conversation with no record is EMPTY, and that is the whole answer:
      // no fault, nothing for the daemon's health to open, and a line at debug.
      if (answeredNoBookYet(err)) {
        LOGGER.debug(
          { cause: err.message },
          "this session's book holds no rows yet; re-announcing an empty live membership for the new watch",
        );
        return [];
      }
      // LOUD, NEVER SILENT: the watch still opens — a consumer told nothing at
      // all is worse off than one told the opening with an empty membership —
      // but the record plane being unreachable is a session-level fact every
      // consumer is entitled to, so it goes out as the fault it is.
      const detail = err instanceof Error ? err.message : String(err);
      LOGGER.error(
        { cause: detail },
        "the record plane could not be read to re-announce the live membership for a new watch",
      );
      pushes.fault(
        sessionFault(
          { kind: "storeUnreachable" },
          LIVE_WORK_COMPONENT,
          `re-announcing live work for a new WatchSession failed: ${detail}`,
        ),
      );
      return [];
    }
  }

  /**
   * The closing row of one live item that ran INSIDE the replaced CLI process,
   * in the vocabulary of the unit the record holds: a spawn's lost terminal, a
   * monitor's ended arm, or, for a subagent resumed by a send, the lost
   * terminal of the agent the store names for that send.
   */
  async function closingInProcessWork(
    agentId: conversationv1.AgentId,
    book: readonly conversationv1.HistoryEntryAt[],
    run: conversationv1.AgentActivityId,
    item: conversationv1.AgentActivity["item"] | undefined,
  ): Promise<PersistEntry> {
    if (item?.case === "monitor") return closingMonitorTerminal(agentId, run, findMonitorCall(book, run));
    if (item?.case === "subagent") return closingSubagentTerminal(agentId, run, item.value);
    // A SEND: the run behind the handle is the agent it resumed, named by the
    // store from the send's recipient. The closing names that agent, so it
    // cannot be read as a spawn of a new one.
    const recipient = resumedRecipient(book, create(conversationv1.DetachedWorkIdSchema, { value: run.value }));
    const agent = recipient.kind === "locator" ? await agentFromStore(recipient.vendorTaskId, "restore") : undefined;
    if (agent === undefined) {
      LOGGER.error(
        {
          work_id: run.value,
          recipient: recipient.kind,
          detail:
            recipient.kind === "locator"
              ? "the store named no agent for the send's recipient"
              : "the send's record states no recipient the vendor resolved",
        },
        "the agent a send resumed could not be named; its run is closed under the send's own id",
      );
    }
    return closingSubagentTerminal(
      agentId,
      run,
      create(conversationv1.AgentSubagentSchema, {
        result: {
          case: "start",
          value: create(conversationv1.AgentSubagentStartSchema, {
            createdAgentId: agent ?? subagentId(run.value),
          }),
        },
      }),
    );
  }

  /**
   * A live handle of this session's lineage that no row of its OWNER's book
   * describes, and that no send resumed: it cannot be announced, because an
   * announcement must state its kind and nothing the record holds names one.
   * The owner is the store's answer for the handle, so a subagent's run is
   * looked for in the subagent's book and only a real loss reaches here.
   *
   * ONE SITE FOR ONE FACT, shared by StartSession and a re-announcement. The
   * store's live set is scoped to this session's lineage, so the handle IS
   * this conversation's work; its absence from the announcement is a
   * record-plane loss, stated at ERROR and never judged by asking the vendor.
   */
  function reportUndescribableWork(handle: conversationv1.DetachedWorkId, owner: conversationv1.AgentId): void {
    LOGGER.error(
      {
        work_id: handle.value,
        owner: owner.value,
        detail: "no row of its owner's book describes this live handle and no send resumed it",
      },
      "live work of this session has no describable record, so its kind is unknown and it cannot be announced",
    );
  }

  /**
   * The run's own START ROW for each live shell whose unit row states no
   * command, read from the run's stored rows (`WatchBashRun` replays them in
   * first-insert order, and the start is written ahead of every other row of
   * the run), so the announcement describes the run from its launch record.
   *
   * Only the first replayed row is read, and the stream is ended at once: it
   * would otherwise stand and follow the run.
   */
  async function bashStartsFor(
    handles: readonly conversationv1.DetachedWorkId[],
  ): Promise<Map<string, conversationv1.AgentBashStart>> {
    const starts = new Map<string, conversationv1.AgentBashStart>();
    for (const handle of handles) {
      try {
        const rows = await deps.persistence.openBashRun(handle, { awaitFirstRow: false });
        for await (const frame of rows) {
          if (frame.result.case === "start") starts.set(handle.value, frame.result.value);
          break;
        }
      } catch (err) {
        if (err instanceof PersistenceError && err.kind === "unknown_work") {
          LOGGER.debug(
            { work_id: handle.value },
            "the store holds no rows for this live shell run; its announcement states no command",
          );
          continue;
        }
        LOGGER.error(
          { work_id: handle.value, cause: err instanceof Error ? err.message : String(err) },
          "the live shell run's own start row could not be read; its announcement states no command",
        );
      }
    }
    return starts;
  }

  /**
   * The open turn AS ANY CONSUMER MAY SEE IT: the daemon's turn, never the
   * shim's own keep-alive.
   *
   * A KEEP-ALIVE IS NEVER A TURN IN FLIGHT to anyone outside this process: its
   * id is the shim's own, minted for a row key, and a daemon told of it would
   * track, draw and wait on a turn it never started. Every verb that answers
   * the daemon about the open turn asks this, never `open` itself.
   */
  function servedOpenTurn(): OpenTurn | undefined {
    // An adopted turn IS served: the daemon learns it from its prompt row and
    // tracks it like any other, and a re-attaching daemon learns it here. It is
    // the vendor turn RUNNING, so it is served ahead of a daemon turn whose
    // send waits in the vendor's queue behind it; that one is served as
    // WAITING (servedTurnsWaiting).
    return adopted ?? (open === undefined || open.keepalive ? undefined : open);
  }

  function servedTurnInFlight(): { turnInFlight?: conversationv1.TurnId } {
    const served = servedOpenTurn();
    return served === undefined ? {} : { turnInFlight: served.id };
  }

  /**
   * The turns WAITING behind the served turn in flight, in the order they will
   * run: the send slot's turn while an adopted turn runs ahead of it. A keep-
   * alive is never served, waiting or not.
   *
   * A daemon that re-attaches while a StartTurn's send waits behind the vendor's
   * own turn was told only of the adopted turn, and closed the waiting one as
   * ended unobserved while the shim went on to run it.
   */
  function servedTurnsWaiting(): conversationv1.TurnId[] {
    if (adopted === undefined || open === undefined || open.keepalive || open === adopted) return [];
    return [open.id];
  }

  /**
   * The prompts sent to JOIN the turn in flight whose fate the vendor has not
   * decided, in the order they were sent ({@link joins}). They join the send
   * slot's turn, which is the served turn in flight whenever a join waits: a
   * join is sent only while that turn runs.
   *
   * A daemon that re-attaches while a join waits was told only of the turn in
   * flight, closed the join as ended unobserved, and then met its fold as a
   * turn it was not holding (2026-12-05).
   */
  function servedTurnsJoining(): conversationv1.TurnId[] {
    return joins.map((join) => join.turn.id);
  }

  function sessionLive(): conversationv1.SessionLive {
    const announceable = live.announceable();
    return create(conversationv1.SessionLiveSchema, {
      ...servedTurnInFlight(),
      liveWork: live.workIds(announceable),
      vendorActivity: vendorActivity(),
    });
  }

  /**
   * What keeps the session from an unforced stand-down: THE ONE JUDGEMENT both
   * Hibernate's ack and KillSession's refusal read, so an acked shim is one an
   * unforced KillSession sent right after it ends.
   *
   * A KEEP-ALIVE HOLDS NOTHING A STAND-DOWN MUST WAIT FOR: it is housekeeping
   * no consumer asked for, and ending it mid-flight costs nothing but its call.
   * The vendor's own state is part of it: a background task that just ended
   * has its hand-back turn queued before any turn or live-work fact says so,
   * and a pending wakeup or cron job runs a turn on its own clock.
   */
  function standDownBlockers(): {
    served: OpenTurn | undefined;
    announceable: readonly LiveWorkEntry[];
    vendorOwes: boolean;
    busy: boolean;
  } {
    const announceable = live.announceable();
    const served = servedOpenTurn();
    const vendorOwes = servedVendorBusy();
    return { served, announceable, vendorOwes, busy: served !== undefined || announceable.length > 0 || vendorOwes };
  }

  /**
   * A refusal's evidence: it names what is live, each item's kind included,
   * because a refusal the daemon's ledger reads as free is the two
   * disagreeing, and this record is the shim's half of that evidence.
   */
  function standDownBlockerFields(blockers: ReturnType<typeof standDownBlockers>): Record<string, unknown> {
    return {
      turn_in_flight: blockers.served?.id.value ?? "",
      live_work: blockers.announceable.length,
      vendor_busy: blockers.vendorOwes,
      live_items: blockers.announceable.map((entry) => ({
        task_id: entry.taskId,
        tool_use_id: entry.toolUseId ?? "",
        task_type: entry.taskType,
      })),
    };
  }

  async function killSession(
    request: shimv1.KillSessionRequest,
  ): Promise<shimv1.KillSessionResponse> {
    if (!started) {
      return killSessionRefused({ kind: "noSession" }, "no session has been started on this shim");
    }
    // THE SHIM IS THE SOLE AUTHORITY ON STAND-DOWN (owner ruling, 2026-10-30),
    // and it decides here, in one step with nothing awaited between the
    // judgement and the teardown.
    const blockers = standDownBlockers();
    const { served, announceable, vendorOwes, busy } = blockers;
    if (busy && !request.force) {
      LOGGER.info(standDownBlockerFields(blockers), "refused KillSession because the session is live and force was not set");
      return killSessionRefused(
        { kind: "live", live: sessionLive() },
        `the session has ${served === undefined ? "no turn" : `turn ${served.id.value}`} in flight and ${announceable.length} live item(s)${vendorOwes ? ", and the vendor is busy" : ""}`,
      );
    }
    const interruptedTurn = served?.id;
    const stopped = live.workIds(live.all());
    await teardown("KillSession");
    const killed = create(conversationv1.SessionKilledSchema, {
      how: busy
        ? {
            case: "forced",
            value: create(conversationv1.SessionKilledForcedSchema, {
              ...(interruptedTurn === undefined ? {} : { interruptedTurn }),
              stoppedWork: stopped,
            }),
          }
        : { case: "idle", value: create(conversationv1.SessionKilledIdleSchema, {}) },
    });
    LOGGER.info({ forced: busy, stopped: stopped.length }, "killed the session");
    endProcess();
    return killSessionClosed(killed);
  }

  /**
   * Ask `main.ts` to end the process, now that the session is torn down.
   *
   * Called AFTER the response message is built and BEFORE it is returned, so
   * the exit is already requested when the handler resolves; `main.ts` is the
   * half that waits for the daemon to hang up before actually exiting.
   */
  function endProcess(how?: SessionLeft): void {
    const code = lostRowsAtStandDown > 0 ? 1 : 0;
    if (deps.endProcess === undefined) {
      LOGGER.info(
        { exit_code: code },
        "the session ended with no process to end; this build drives the engine in-process",
      );
      return;
    }
    deps.endProcess(code, how);
  }

  /**
   * The teardown, in the one order that works.
   *
   * Callbacks first (an unresolved `canUseTool` wedges the vendor), then the
   * live work, then the query, then the store. Ending the query first would
   * abandon writes the record needs.
   */
  async function teardown(reason: string): Promise<void> {
    if (standingDown) return;
    standingDown = true;
    gate.standDown(reason, "abandoned");
    deps.fold.reportDroppedHooks(`the session stood down: ${reason}`);
    // A CALL WAITING ON A TURN BOUNDARY THAT WILL NEVER COME still gets an
    // answer: leaving the daemon holding a promise nothing can settle is worse
    // than telling it the change did not land.
    pendingModel.take()?.resolve(
      setSessionModelRefused(
        { kind: "vendorRefused" },
        `the session stood down before the turn ended (${reason}); the model change did not land`,
      ),
    );
    pendingEffort.take()?.resolve(
      setSessionEffortRefused(
        { kind: "vendorRefused" },
        `the session stood down before the turn ended (${reason}); the effort change did not land`,
      ),
    );
    cadence?.stop();
    networkResume.stop(reason);
    vendorErrorRetry.stop(reason);
    const active = query;
    if (active !== undefined) {
      // SNAPSHOT FIRST. Stopping a task provokes the vendor's own
      // `task_notification`, which retires the entry from the live table — so
      // reading the table again afterwards asks what is STILL live and gets
      // exactly the items this teardown did not have to close. It is taken
      // again once the interrupt has answered, and this first one stands when
      // the interrupt never does.
      const snapshot = { stopping: live.all(), abandoned: false };
      // AN IDLE VENDOR IS ASKED NOTHING. With no turn open (a keep-alive
      // included) and nothing live, there is nothing for an interrupt or a
      // stop to end: closing the query below ends the vendor process whole.
      // An idle vendor was asked anyway and often never answered (2026-10-17:
      // 19 of 23 idle stand-downs spent the whole budget on it, at ERROR).
      if (open === undefined && snapshot.stopping.length === 0) {
        LOGGER.debug({ reason }, "nothing is in flight; the teardown asks the vendor to interrupt and stop nothing");
      } else {
        // THE VENDOR'S HALF IS BOUNDED, as one stage. A restart is asked for
        // because something is stuck, and the vendor is the likeliest thing to be
        // (2026-10-02: a vendor that never answered its first control request).
        // Its interrupt and its per-task stops were awaited with no bound, so a
        // forced `KillSession` on a stuck vendor never answered: the daemon
        // escalated to the process kill, and the shell runs this teardown owed
        // a terminal stayed open in the store, for the next shim to re-announce
        // as live. The stops are asked AT ONCE, so one task the vendor cannot
        // stop does not keep the others from being asked.
        //
        // THE OPEN TURN IS ENDED THE MOMENT THE INTERRUPT ANSWERS, in the same
        // continuation, exactly as it was before this stage was bounded: the
        // vendor's own `by_user` result for the interrupt follows it down the
        // message loop, and a teardown that yielded first let that result end
        // the turn as a user's stop instead of the host shutdown it is.
        await withBudget(
          stopVendorWork(active, snapshot, () => endTurnsForTeardown(reason)),
          watcherConclusionBudgetMs,
          LOGGER.message("the vendor did not answer the teardown's interrupt and per-task stops within its budget; the stopped shell runs are closed and the stand-down goes on"),
        );
        // A LATE INTERRUPT ASKS NOTHING MORE: the stand-down has moved on and
        // the query is about to be closed under it.
        snapshot.abandoned = true;
        concludeStoppedRuns(snapshot.stopping);
      }
    }
    // A no-op when the interrupt answered in time; otherwise the turn ends here.
    endTurnsForTeardown(reason);
    keepaliveScope.abandon(`the session is being torn down: ${reason}`);
    prompts?.close();
    letQueryGo();
    if (active !== undefined) closeQuery(active);
    query = undefined;
    endVendorProcessWork(`the session is being torn down: ${reason}`);
    // BOUNDED, BECAUSE A CLOSED QUERY IS NOT A PROMISE THAT SETTLES. `close()`
    // is the vendor's own end-of-stream signal, but nothing in the SDK's
    // declared surface guarantees the iterator this loop is parked in ever
    // completes after one -- and a compaction that already closed a query on
    // this conversation is exactly the shape that leaves one parked forever.
    // The stand-down cannot be the thing that never finishes, so the wait is
    // given the same budget a tail's conclusion gets and the overrun is stated
    // at error level rather than swallowed.
    const ending = loop;
    const endingPark = loopPark;
    loop = undefined;
    loopPark = undefined;
    if (ending !== undefined) {
      await withBudget(
        ending.catch(() => undefined),
        watcherConclusionBudgetMs,
        LOGGER.message("the vendor message loop did not end within its budget after the query was closed; standing down without it"),
        () => loopParkFields(endingPark, deps.nowMs()),
      );
    }
    // A23: the stand-down is only clean if the record actually landed. The
    // lost-row count decides the exit code, and a nonzero one is stated here
    // as well as in the writer's own drop records, so the reason a stand-down
    // exited nonzero is readable without correlating two logs.
    const flushed = await deps.persistence.flush();
    lostRowsAtStandDown = flushed.lostRows;
    if (flushed.lostRows > 0) {
      LOGGER.error(
        { reason, lost_rows: flushed.lostRows, detail: "store writes remained unacknowledged at stand-down" },
        "stood the session down with rows the store never acked; the record is incomplete",
      );
    }
    await concludeWatchers();
    await concludeBashWatchers();
    // ABANDONED, NOT CLOSED (measured 2026-11-23, node 24.2 on macOS): each
    // platform watch's close blocked the event loop while libuv rebuilt its
    // FSEvents stream, 2914ms for 29 watches and 6032ms for 35, so this
    // KillSession missed the daemon's bound and the shim was SIGKILLed. Every
    // teardown ends the process, and the exit releases every watch in under
    // 20ms, so the teardown only stops the watch reporting (skill-watch.ts).
    skillWatch.abandon();
    pushes.standDown();
    await releaseClaims();
  }

  /**
   * End every turn the teardown owes an end, as interrupted by host shutdown,
   * and clear the turn slot. Idempotent: once the slot is cleared there is no
   * turn left owed, so a second call writes nothing.
   *
   * BEFORE `open` IS CLEARED: the terminal names the turn, and a teardown that
   * forgot the turn first would have nothing to write it for.
   */
  function endTurnsForTeardown(reason: string): void {
    writeHostShutdownTerminal(reason);
    setOpen(undefined);
  }

  /**
   * The teardown's vendor half: interrupt the query, re-take the snapshot of
   * what is live, and ask the vendor to stop every item of it at once.
   *
   * NOTHING HERE MAY END THE TEARDOWN. A refused interrupt or stop is warned
   * and the rest goes on; the caller bounds the whole of it, because a vendor
   * that answers nothing is the case a restart exists for.
   */
  async function stopVendorWork(
    active: QueryLike,
    snapshot: { stopping: readonly LiveWorkEntry[]; abandoned: boolean },
    interrupted: () => void,
  ): Promise<void> {
    try {
      await active.interrupt();
    } catch (err) {
      // A VENDOR CHILD THAT HAS ALREADY ENDED REFUSED NOTHING: the stand-down's
      // signal reached it too, and the interrupt had nothing left to end. Its
      // exit is recorded before the SDK hears of it (noteVendorExit's listener
      // is registered at spawn, ahead of the SDK's own), so the fact is set by
      // the time this rejection arrives.
      if (vendorExit !== undefined) {
        LOGGER.info(
          { cause: err instanceof Error ? err.message : String(err), ...vendorDeathFields() },
          "the vendor child had already ended, so the teardown's interrupt had nothing to end; continuing",
        );
        return;
      }
      // warn: a defect because teardown continued after the vendor refused its interrupt.
      LOGGER.warn(
        { cause: err instanceof Error ? err.message : String(err) },
        "the vendor refused the interrupt during teardown; continuing",
      );
    }
    if (snapshot.abandoned) {
      LOGGER.debug(
        { stopping: snapshot.stopping.length },
        "the vendor answered the teardown's interrupt after its budget; the stops it would have asked are not sent",
      );
      return;
    }
    interrupted();
    snapshot.stopping = live.all();
    await Promise.all(
      snapshot.stopping.map(async (entry) => {
        try {
          await active.stopTask(entry.taskId);
        } catch (err) {
          // warn: a defect because teardown continued after a detached item could not be stopped.
          LOGGER.warn(
            { task_id: entry.taskId, cause: err instanceof Error ? err.message : String(err) },
            "could not stop a detached item during teardown; continuing",
          );
        }
      }),
    );
  }

  /**
   * Write the interrupted terminal for every shell run this teardown stopped.
   *
   * THE ACT WAS OURS, SO THE RECORD IS OURS. A detached shell's rows are
   * normally the sidecar's, read off the spool — but a run stopped as the
   * session dies may have no sidecar left to read the spool's `EXIT=` line, and
   * "every started thing eventually gets a terminal row" is unconditional.
   * Re-writing the same upsert key is absorbed, so a sidecar that does see the
   * line later cannot produce a second, conflicting terminal.
   *
   * A SUBAGENT IS NOT A SHELL: its terminal is the spawn unit's, written where
   * subagent terminals are written, so only shell work is closed here.
   */
  function concludeStoppedRuns(entries: readonly LiveWorkEntry[]): void {
    const agent = identity?.agentId;
    if (agent === undefined) return;
    const closing: PersistEntry[] = [];
    for (const entry of entries) {
      const handle = entry.toolUseId;
      if (handle === undefined || handle === "") {
        // Tracked for liveness, addressable by nobody: there is no unit to
        // settle, and inventing one would put work on a stream that never
        // announced it.
        LOGGER.debug(
          { task_id: entry.taskId },
          "a stopped detached item names no originating call; it has no unit to settle",
        );
        continue;
      }
      // THE SAME RULE THE FOLD USES (`settlesAsSubagent`): `task_started`
      // states `local_agent` for a spawned agent and `local_bash` for a shell,
      // and an UNSTATED kind is an agent. Only a stated non-agent kind is a
      // shell run, and only a shell run's terminal is ours to write.
      if (isAgentTaskType(entry.taskType)) {
        continue;
      }
      closing.push(
        stoppedBashTerminal(
          agent,
          toolCallActivityId(handle),
          create(conversationv1.AgentBashCommandSchema, { line: entry.description }),
        ),
      );
    }
    if (closing.length === 0) return;
    deps.persistence.write(closing);
    LOGGER.info({ closed: closing.length }, "closed the shell runs this teardown stopped, as interrupted by the user");
  }

  /**
   * Wait for every open `WatchBash` stream to end.
   *
   * A bash stream concludes ITSELF once the terminal row reaches it — the store
   * ends `WatchBashRun` after a terminal — so there is nothing to conclude
   * here, only something to WAIT FOR. Exiting the process first would cut the
   * stream exactly where its terminal was owed, which a consumer reads as a
   * transport failure rather than as the interrupted arm it was promised.
   */
  async function concludeBashWatchers(): Promise<void> {
    const open = [...bashWatchers];
    if (open.length === 0) return;
    await Promise.all(
      open.map((entry) =>
        withBudget(
          entry.ended,
          watcherConclusionBudgetMs,
          LOGGER.message("the WatchBash stream on {work_id} did not end within its conclusion budget", { work_id: entry.work.value }),
        ),
      ),
    );
    bashWatchers.clear();
  }

  /**
   * End every open `WatchAgent` tail, after it has served what the teardown
   * wrote.
   *
   * The order is the whole point: the terminals are already DURABLE (the flush
   * above returned), so the book's head names the last row a consumer is owed.
   * Each tail is concluded through it and then awaited, so the interrupted
   * terminal reaches the consumer before the stream ends — and before the
   * process does. Cutting the tails instead would surface to the daemon as a
   * transport failure exactly where a terminal was expected.
   */
  async function concludeWatchers(): Promise<void> {
    const open = [...watchers];
    if (open.length === 0) return;
    await Promise.all(
      open.map(async (entry) => {
        let head: conversationv1.HistoryPointer | undefined;
        try {
          head = await bookHead(entry.agent);
          entry.page.concludeThrough(head);
        } catch (err) {
          // The head could not be read, so there is no pointer to conclude
          // through; ending the tail now is still better than cutting it later.
          // warn: a defect because watcher conclusion continued without a durable book head.
          LOGGER.warn(
            { agent: entry.agent.value, cause: err instanceof Error ? err.message : String(err) },
            "could not read a book's head while concluding its watcher; ending the tail unbounded",
          );
          entry.page.concludeThrough(undefined);
        }
        await withBudget(
          entry.ended,
          watcherConclusionBudgetMs,
          LOGGER.message("the WatchAgent tail on {agent_id} did not end within its conclusion budget", { agent_id: entry.agent.value }),
          // WHERE THE TAIL STOOD says which side held it: served short of the
          // head is a consumer not reading, served through it is one that
          // read everything and did not let the stream end (2026-11-13: 13
          // tails ran out the budget in the minute after a handover). HOW IT
          // OPENED says whether the head was ever on the tail's side of its
          // opening mark at all.
          () => {
            const opened = entry.page.openedOn();
            return {
              agent: entry.agent.value,
              concluded_through: head?.value,
              served_through: entry.page.servedThrough(),
              opening: opened.opening,
              opened_through: opened.mark,
              newest_at_open: opened.newest,
              deferred: opened.deferred,
            };
          },
        );
      }),
    );
    watchers.clear();
  }

  /**
   * Whether THIS session vouches for an agent id — the producer's own answer to
   * "does this name an agent at all".
   *
   * ONE PREDICATE, used by every caller that needs it. The record plane treats
   * it as the licence to serve a book the store holds no rows for, so a second
   * hand-rolled copy of these conditions would let two callers disagree about
   * whether the same id names an agent.
   */
  function knowsAgent(agent: conversationv1.AgentId): boolean {
    const value = agent.value;
    if (value === "") return false;
    if (identity !== undefined && value === identity.agentId.value) return true;
    if (live.byToolUseId(value) !== undefined) return true;
    if (live.retired(value)) return true;
    return announcedAgents.has(value);
  }

  /** The newest pointer in one agent's book, or absence when the book is empty. */
  async function bookHead(
    agent: conversationv1.AgentId,
  ): Promise<conversationv1.HistoryPointer | undefined> {
    // BOUNDED FOR THE SAME REASON THE CONCLUSION IS. This runs inside the
    // teardown, and the store call carries no deadline of its own: a store that
    // never answers would leave KillSession hanging with the tail unconcluded.
    // Rejecting hands the caller's own catch the honest outcome -- the head
    // could not be read -- instead of stalling the stand-down.
    return deadline(
      // A ONE-SHOT READ OF THE POINTER ALONE. `readBookHead` opens page-only,
      // so the store mints no watch token for a tail this teardown will never
      // stand, and tail-only, so it reads no line: the head comes off the
      // store's place index. It was read off a repaint page, and that page's
      // 50-frame scan is what outlasted this budget under disk contention
      // (2026-10-06, `definitions`); watch for a page read creeping back here.
      //
      // THE PRODUCER VOUCHES HERE TOO. A session killed before its first turn
      // has an agent with no book, and asking the store for one earned an
      // `unknown_agent` refusal on every such teardown. The head of a book that
      // does not exist is absence.
      deps.persistence.readBookHead(agent, () => knowsAgent(agent)),
      watcherConclusionBudgetMs,
      `the store did not answer for ${agent.value}'s book within ${watcherConclusionBudgetMs}ms`,
    );
  }

  /**
   * Await `work`, giving up loudly after `budgetMs`.
   *
   * A LAST RESORT and never the mechanism: the tail's own end settles this in
   * microseconds. It exists only so a consumer that stopped pulling its stream
   * cannot keep a killed shim alive forever.
   */
  /** The conclusion budget this session actually bounds its tails on. */
  const watcherConclusionBudgetMs =
    deps.watcherConclusionBudgetMs ?? WATCHER_CONCLUSION_BUDGET_MS;

  /**
   * Await `work`, REJECTING when `budgetMs` elapses first.
   *
   * The sibling of {@link withBudget}, for the awaits whose caller already has
   * an error path worth taking: this one surfaces the overrun as a failure the
   * caller handles, where `withBudget` merely gives up on work nobody is
   * waiting on an answer from.
   */
  async function deadline<T>(work: Promise<T>, budgetMs: number, complaint: string): Promise<T> {
    let timer: ReturnType<typeof setTimeout> | undefined;
    const expiry = new Promise<never>((_resolve, reject) => {
      timer = setTimeout(() => reject(new Error(complaint)), budgetMs);
      timer.unref?.();
    });
    try {
      return await Promise.race([work, expiry]);
    } finally {
      if (timer !== undefined) clearTimeout(timer);
    }
  }

  async function withBudget(
    work: Promise<void>,
    budgetMs: number,
    complaint: LogMessage,
    overrun: () => Record<string, unknown> = () => ({}),
  ): Promise<void> {
    let timer: ReturnType<typeof setTimeout> | undefined;
    const expiry = new Promise<"expired">((resolve) => {
      timer = setTimeout(() => resolve("expired"), budgetMs);
      timer.unref?.();
    });
    try {
      const outcome = await Promise.race([work.then(() => "ended" as const), expiry]);
      if (outcome === "expired") {
        LOGGER.error({ ...overrun(), budget_ms: budgetMs, detail: renderMessage(complaint) }, complaint);
      }
    } finally {
      if (timer !== undefined) clearTimeout(timer);
    }
  }

  /**
   * THE WORKSPACE'S BOOK, NAMED ON EVERY StartSession ANSWER
   * (shim.v1.StartSessionResponse.book): the started session's main agent, or
   * the identity this workspace persisted when no session settled one (a cold
   * gate, a vendor that would not start). The daemon records it and reads the
   * workspace's history from the store with it, so it never needs this shim up
   * to show the conversation. A workspace that never settled an identity names
   * none.
   */
  async function statingBook(response: shimv1.StartSessionResponse): Promise<shimv1.StartSessionResponse> {
    const persisted = identity === undefined ? await identityStore.read() : undefined;
    const book = identity?.agentId ?? (persisted === undefined ? undefined : mainAgentId(persisted));
    if (book !== undefined) response.book = book;
    return response;
  }

  // -- handing the session to another shim (engine/detach.ts) ----------------

  /**
   * What is in progress that only this process can finish, or absence. Each is
   * a promise, a timer or a caller of this shim's own, which no copy carries.
   */
  function detachBlocker(): string | undefined {
    const active = query;
    if (active === undefined || standingDeath !== undefined) return "the session has no vendor query";
    if (standingDown) return "the session is standing down";
    if (rollingBack || restartSettling !== undefined || rollbackBoot !== undefined) return "a rollback is settling";
    if (verbsRunning.size > 0) return `calls to this shim are being answered: ${[...verbsRunning.values()].join(", ")}`;
    if (backgroundRunning.size > 0) return `the shim is still settling ${[...backgroundRunning.values()].join(", ")}`;
    if (stopCommand !== undefined || stopBound !== undefined) return "a stopped turn waits for its result";
    if (open?.keepalive === true || parkedBeatsInFlight > 0) return "a keep-alive is running";
    if (rewindWatch !== undefined) return "a keep-alive's rewind has not been answered";
    if (prompts !== undefined && prompts.pending > 0) return "the vendor has not taken a prompt sent to it";
    const child = childOf.get(active)?.held;
    return (
      keepaliveScope.uncarried ??
      peerAdmissions.uncarried ??
      networkResume.uncarried ??
      vendorErrorRetry.uncarried ??
      (child === undefined ? undefined : controlBlocker(child, gate.pendingCount))
    );
  }

  /** Everything this shim knows about the session, as it stands (engine/carry.ts). */
  function carried(): SessionCarry {
    if (profile === undefined || workspaceName === undefined || announcedStart === undefined || cadence === undefined) {
      throw new Error("shim session: a session that never started was asked for its state");
    }
    return {
      identity: requireIdentity().carry(),
      agentBinary: carryAgentBinary(),
      engine: {
        bridgeOwedToNetwork: bridgeOwedToNetwork !== undefined,
        remotePromptsWaiting,
        skillsStale,
        recordedOriginalVendorSessionId,
        open,
        adopted,
        joins,
        failedCompactionError,
        stopConcluded,
        lastRollbackSettled,
        rolledBackTurns,
        inheritedBooks,
        effectiveModel,
        profile,
        autoCompaction,
        permissionMode,
        modelCatalog,
        workspaceName,
        announcedStart,
        keepaliveCount,
        vendorStderrTail,
        coldCompactionFigures,
        coldCompactionRequestedModel,
        announcedAgents,
        lastChange,
        converterDegraded,
        converterDefectThisTurn,
        catalogCommands,
        catalogSkillFiles,
        rateLimitReadings,
        lastMainRecordMs,
        lastLevelKey,
        vendorBusy,
        servedVendorBusyLast,
      },
      parts: {
        pushes: pushes.carry(),
        live: live.carry(),
        shellRunStarts: shellRunStarts.carry(),
        foreground: foreground.carry(),
        openActivity: openActivity.carry(),
        rewind: rewind.carry(),
        forkPoints: forkPoints.carry(),
        keepaliveScope: keepaliveScope.carry(),
        cadence: cadence.carry(),
        measurements: measurements.carry(),
        sends: sends.carry(),
        responseWait: responseWait.carry(),
        ownSends: ownSends.carry(),
        remoteControl: remoteControl.carry(),
        peerAdmissions: peerAdmissions.carry(),
        networkResume: networkResume.carry(),
        vendorErrorRetry: vendorErrorRetry.carry(),
        skillWatch: skillWatch.carry(),
        gate: gate.carry(),
        turns: turns.carry(),
        liveCompaction: liveCompaction.carry(),
        fold: deps.fold.carry(),
      },
    };
  }

  /**
   * Take over everything {@link carried} answered in the shim before this one.
   * Before the query exists, so the first message it brings finds the session
   * exactly as the last one left it.
   */
  function adopt(carry: SessionCarry): void {
    const { engine, parts } = carry;
    identity = SessionIdentity.carried(identityStore, carry.identity);
    adoptAgentBinary(carry.agentBinary);
    remotePromptsWaiting = engine.remotePromptsWaiting;
    skillsStale = engine.skillsStale;
    recordedOriginalVendorSessionId = engine.recordedOriginalVendorSessionId;
    open = engine.open;
    adopted = engine.adopted;
    joins = engine.joins;
    failedCompactionError = engine.failedCompactionError;
    for (const turn of engine.stopConcluded) stopConcluded.add(turn);
    lastRollbackSettled = engine.lastRollbackSettled;
    for (const turn of engine.rolledBackTurns) rolledBackTurns.add(turn);
    inheritedBooks = engine.inheritedBooks;
    effectiveModel = engine.effectiveModel;
    autoCompaction = engine.autoCompaction;
    permissionMode = engine.permissionMode;
    modelCatalog = engine.modelCatalog;
    keepaliveCount = engine.keepaliveCount;
    vendorStderrTail = engine.vendorStderrTail;
    coldCompactionFigures = engine.coldCompactionFigures;
    coldCompactionRequestedModel = engine.coldCompactionRequestedModel;
    for (const agent of engine.announcedAgents) announcedAgents.add(agent);
    lastChange = engine.lastChange;
    converterDegraded = engine.converterDegraded;
    converterDefectThisTurn = engine.converterDefectThisTurn;
    catalogCommands = engine.catalogCommands;
    catalogSkillFiles = engine.catalogSkillFiles;
    for (const [name, reading] of engine.rateLimitReadings) rateLimitReadings.set(name, reading);
    lastMainRecordMs = engine.lastMainRecordMs;
    lastLevelKey = engine.lastLevelKey;
    vendorBusy = engine.vendorBusy;
    servedVendorBusyLast = engine.servedVendorBusyLast;
    // THE RUNTIME IS THIS PROCESS'S; the agent binary is the child's.
    announcedStart = create(conversationv1.SessionStartedSchema, {
      ...engine.announcedStart,
      runtime: create(conversationv1.SessionRuntimeSchema, {
        shimBuildSha: deps.runtime.shimBuildSha,
        sdkVersion: deps.runtime.sdkVersion,
        agentBinaryVersion: requireSessionRuntime().agentBinaryVersion,
      }),
    });
    pushes.adopt(parts.pushes);
    live.adopt(parts.live);
    shellRunStarts.adopt(parts.shellRunStarts);
    foreground.adopt(parts.foreground);
    openActivity.adopt(parts.openActivity);
    rewind.adopt(parts.rewind);
    forkPoints.adopt(parts.forkPoints);
    keepaliveScope.adopt(parts.keepaliveScope);
    measurements.adopt(parts.measurements);
    sends.adopt(parts.sends);
    responseWait.adopt(parts.responseWait);
    ownSends.adopt(parts.ownSends);
    remoteControl.adopt(parts.remoteControl);
    peerAdmissions.adopt(parts.peerAdmissions);
    networkResume.adopt(parts.networkResume);
    vendorErrorRetry.adopt(parts.vendorErrorRetry);
    skillWatch.adopt(parts.skillWatch);
    gate.adopt(parts.gate);
    turns.adopt(parts.turns);
    liveCompaction.adopt(parts.liveCompaction);
    deps.fold.adopt(parts.fold);
    // LAST: it reads the live table to schedule its beat.
    cadence = newCadence();
    cadence.adopt(parts.cadence);
  }

  const childRecord = heldChildRecord(heldChildFile(deps.env.stateDir, workspaceKey));

  const detach = new SessionDetach(
    {
      refuses: () => (started ? undefined : "no_session"),
      blocker: detachBlocker,
      child: () => (query === undefined ? undefined : childOf.get(query)?.held),
      copy: () => copyCarry(carried()),
      flush: async () => (await deps.persistence.flush()).lostRows,
      write: (shape, copy, cut) => writeCarry({ stateDir: deps.env.stateDir, workspaceKey }, shape, copy, cut),
      letGo,
    },
    deps.detachBusyBoundMs,
  );

  /**
   * The session is another shim's: end this one's hold on it without ending
   * anything in it. The query is closed only as a client; its child is let go
   * already, so the close reaches nobody.
   */
  async function letGo(): Promise<void> {
    standingDown = true;
    const active = query;
    query = undefined;
    prompts = undefined;
    cadence?.stop();
    letQueryGo();
    if (active !== undefined) closeQuery(active);
    // EVERY TAIL IS SERVED THROUGH WHAT THIS SHIM WROTE, then ends: the reader
    // opens it again on the next shim from there.
    await concludeWatchers();
    skillWatch.abandon();
    pushes.standDown();
    await releaseClaims();
  }

  /** Let go of the running session for the shim that replaces this one, or answer why not. */
  async function detachSession(request: shimv1.DetachSessionRequest): Promise<shimv1.DetachSessionResponse> {
    const outcome = await detach.detach(request.successor?.value ?? "", deps.carryShape);
    switch (outcome.kind) {
      case "detached":
        endProcess("handed_over");
        return detachSessionDetached(outcome.carryPath);
      case "no_session":
        return detachSessionRefused({ kind: "noSession" }, outcome.detail);
      case "shape_differs":
        return detachSessionRefused({ kind: "shapeDiffers", own: deps.carryShape }, outcome.detail);
      case "busy":
        return detachSessionRefused({ kind: "busy" }, outcome.detail);
      case "handoff_failed":
        return detachSessionRefused({ kind: "handoffFailed" }, outcome.detail);
    }
  }

  /**
   * Take over the running session another shim let go of (StartSession's
   * `attach` source), and answer it as it stands.
   *
   * A FAILED ATTACH ENDS THE CHILD AND THEN THIS SHIM. The session's state is
   * already taken over by then, so what the child had in flight is concluded as
   * a stand-down concludes it, and no later start finds this process holding
   * half a session: the daemon resumes the conversation on another shim.
   */
  async function attachSession(
    request: shimv1.StartSessionRequest,
    source: shimv1.StartSessionAttach,
  ): Promise<shimv1.StartSessionResponse> {
    const beganMs = performance.now();
    let file: CarryFile;
    try {
      file = takeCarry(source.detached?.carryPath ?? "", deps.carryShape);
    } catch (err) {
      const left = err instanceof CarryUnreadableError ? err.cut : undefined;
      return failAttach(err, () => (left === undefined ? childRecord.endLeftover() : endLeftoverChild(left.child).then(() => undefined)));
    }
    const { session: carry, cut } = file;
    const refused = await claimSession(carry.identity.vendorSessionId, cut);
    if (refused !== undefined) {
      // WHOEVER HOLDS THE CLAIM IS NOT RUNNING THIS CHILD, so it is ended here.
      await endLeftoverChild(cut.child);
      return refused;
    }
    const readMs = performance.now();
    let created: QueryLike | undefined;
    try {
      profile = profileFromProto(request.profile);
      workspaceName = request.workspaceName;
      deps.persistence.setProducer(carry.identity.originalVendorSessionId);
      adopt(carry);
      setClaudeSessionId(carry.identity.vendorSessionId);
      skillWatch.start();
      created = await startQuery({ kind: "resume", resumeSessionId: carry.identity.vendorSessionId }, { attach: cut });
      if (carry.engine.bridgeOwedToNetwork) bridgeOwedToNetwork = created;
      const adoptedMs = performance.now();
      const askedAtMs = deps.nowMs();
      modelCatalog = modelOptions(await withinBound(created.supportedModels(), deps.liveSignalTimeoutMs ?? LIVE_SIGNAL_TIMEOUT_MS, "supportedModels"));
      // THE VENDOR PUTS ITS OPEN ASKS TO A NEW CLIENT IN THE SAME ANSWER that
      // let this call through, so by the next turn of the event loop the gate
      // has heard every one it still waits on.
      await new Promise((resolve) => setImmediate(resolve));
      const withdrawn = gate.rejoined("the vendor put every ask it still waits on to this shim");
      started = true;
      LOGGER.info(
        {
          vendor_session_id: carry.identity.vendorSessionId,
          holder_pid: cut.child.holderPid,
          undelivered_bytes: cut.undelivered.length,
          turn_in_flight: servedOpenTurn()?.id.value ?? "",
          live_work: live.announceable().length,
          open_asks: gate.pendingCount,
          withdrawn_asks: withdrawn,
          claim_ms: Math.round(readMs - beganMs),
          adopt_ms: Math.round(adoptedMs - readMs),
          answered_ms: deps.nowMs() - askedAtMs,
          ...profileFacts(profile),
        },
        "took over a running session; its vendor child, turn and detached work go on",
      );
      const session = await reannounceStart();
      if (session === undefined) throw new Error("the carried session was never announced");
      return startSessionStarted(session);
    } catch (err) {
      return failAttach(err, async () => {
        started = false;
        await teardown("the running session could not be taken over");
        // A QUERY THAT WAS NEVER OPENED left the child to its holder.
        if (created === undefined) await endLeftoverChild(cut.child);
        else await awaitChildExit(created);
      });
    }
  }

  /** The attach failed with ERR: end the child with END, then answer and end this shim. */
  async function failAttach(err: unknown, end: () => Promise<void>): Promise<shimv1.StartSessionResponse> {
    const detail = withVendorStderr(err instanceof Error ? err.message : String(err));
    LOGGER.error({ cause: err, ...vendorDeathFields() }, "the running session could not be taken over; its vendor child is ended, and this shim with it");
    await end();
    endProcess("attach_failed");
    return startSessionRefused({ kind: "attachFailed" }, detail);
  }

  const engine: SessionEngine = {
    pushes,
    onSdkMessage,
    startSession: async (request) => statingBook(await startSessionAsked(request)),
    summarizeConversation: (request) => summarizeConversation(request),
    // `subscribe()` runs EAGERLY here, at the open, not at the consumer's first
    // pull: the diagnostics frame is seeded into the subscriber's queue by that
    // call, and a generator that only subscribed on first `next()` would leave
    // the daemon unable to tell "not ready" from "refused".
    watchSession: () => {
      const cursor = new MeasurementsCursor(measurements);
      return withMeasurements(
        watchSessionFrames(pushes.subscribe(), reannounceStart, () => standingDeath, () => lastRollbackSettled, cursor),
        measurements,
        deps.measurementsWait,
        cursor,
      );
    },
    // EVERY CALL THAT NEEDS THE VENDOR WAITS FOR A ROLLBACK'S RESTART TO SETTLE
    // (`restartSettling`); reads and watches do not.
    setSessionModel: afterRestart(setSessionModel),
    setSessionEffort: afterRestart(setSessionEffort),
    setSessionPermissionMode: afterRestart(setSessionPermissionMode),
    setSessionRemoteControl: afterRestart(setSessionRemoteControl),
    setSessionAutoCompaction: afterRestart(setSessionAutoCompaction),
    hibernate: afterRestart(hibernate),
    sendKeepalive: afterRestart(sendKeepalive),
    retryVendorErrorNow: afterRestart(retryVendorErrorNow),
    networkChanged: () => Promise.resolve(networkChanged()),
    killSession: afterRestart(killSession),
    // NOT COUNTED AS A VERB: it is what waits for them.
    detachSession,
    describeCarry: () => Promise.resolve(carryDescribed(deps.carryShape)),
    startTurn: afterRestart((request: shimv1.StartTurnRequest, signal?: AbortSignal) => turns.startTurn(request, signal), "startTurn"),
    watchAgent: (request, signal) => turns.watchAgent(request, signal),
    updateAgent: afterRestart((request: shimv1.UpdateAgentRequest) => turns.updateAgent(request), "updateAgent"),
    killTurn: afterRestart((request: shimv1.KillTurnRequest) => turns.killTurn(request), "killTurn"),
    rollBackSession: afterRestart(rollBackSession),
    watchBash: (request) => turns.watchBash(request),
    stopBash: afterRestart((request: shimv1.StopBashRequest) => turns.stopBash(request), "stopBash"),
    detachForeground: afterRestart((request: shimv1.DetachForegroundRequest) => turns.detachForeground(request), "detachForeground"),
    readTranscripts: () => Promise.resolve(readTranscriptsHere()),
    resolvePeerDelivery: (request) => resolvePeerDeliveryHere(request),
    resolveVendorTask: (request) => resolveVendorTaskHere(request),
    getForkPoint: () => Promise.resolve(getForkPoint()),
    reviseResponse: afterRestart(reviseSettledResponse),
    forkSession: afterRestart(forkSession),
    resetKeepalives: afterRestart(resetKeepalives),
    standDown: async (reason: string) => {
      if (restartSettling !== undefined) await restartSettling;
      // A DETACH UNDER WAY SETTLES FIRST: past its outcome the session is
      // either whole here again or another shim's, never half of each.
      await detach.settled;
      if (detach.detached) return 0;
      await teardown(reason);
      return lostRowsAtStandDown > 0 ? 1 : 0;
    },
  };
  return engine;
}

/** One end of a peer delivery on the wire: its session, or not recorded. */
function deliveryEndOf(session: conversationv1.AgentId | undefined): shimv1.ResolvePeerDeliveryEnd {
  return create(shimv1.ResolvePeerDeliveryEndSchema, {
    end:
      session === undefined
        ? { case: "notRecorded", value: create(shimv1.ResolvePeerDeliveryNotRecordedSchema, {}) }
        : { case: "session", value: session },
  });
}

/**
 * The watch's frames: the opening diagnostics, the re-announcement, then facts.
 *
 * THE DIAGNOSTICS GO FIRST AND ALONE. It is the readiness signal a consumer may
 * open this stream before anything else to receive, and connect surfaces a
 * server-stream refusal only at the first Receive — so nothing may be computed
 * ahead of it. The re-announcement follows it, on EVERY new watch, which is
 * what lets a daemon that adopts an already-started shim attach purely.
 *
 * A session that has not started yet re-announces nothing: there is no opening
 * to re-state, and the diagnostics already said so.
 *
 * A DEAD QUERY IS RE-ANNOUNCED TOO, after the opening: a daemon that adopts
 * this shim after the death would otherwise attach to a session it believes
 * can take a prompt, and learn otherwise only from a refused StartTurn.
 */
async function* watchSessionFrames(
  updates: AsyncIterable<conversationv1.SessionUpdate>,
  reannounce: () => Promise<conversationv1.SessionStarted | undefined>,
  standingDeath: () => conversationv1.SessionQueryDied | undefined,
  lastRollback: () => conversationv1.SessionRollbackSettled | undefined,
  cursor: MeasurementsCursor,
): AsyncIterable<shimv1.WatchSessionResponse> {
  let opened = false;
  for await (const update of updates) {
    // A COUNTED CALL IS STATED BEFORE THE NEXT FRAME (shim.v1.ShimMeasurements
    // vendor_spend), once the opening frames, whose order is the readiness
    // protocol, are out: whatever this update tells the daemon, a keep-alive's
    // answer included, it learns with the spend that preceded it folded.
    const owed = opened ? cursor.owedSpend() : undefined;
    if (owed !== undefined) yield owed;
    yield create(shimv1.WatchSessionResponseSchema, {
      frame: { case: "update", value: update },
    });
    if (opened) continue;
    opened = true;
    const started = await reannounce();
    if (started !== undefined) {
      yield create(shimv1.WatchSessionResponseSchema, {
        frame: { case: "sessionStarted", value: started },
      });
    }
    const died = standingDeath();
    if (died !== undefined) {
      yield create(shimv1.WatchSessionResponseSchema, {
        frame: {
          case: "update",
          value: create(conversationv1.SessionUpdateSchema, { update: { case: "queryDied", value: died } }),
        },
      });
    }
    // THE LAST ROLLBACK'S SETTLE IS RESTATED, so a daemon whose watch was
    // re-opened while a restart settled still learns how it did.
    const settled = lastRollback();
    if (settled !== undefined) {
      yield create(shimv1.WatchSessionResponseSchema, {
        frame: {
          case: "update",
          value: create(conversationv1.SessionUpdateSchema, { update: { case: "rollbackSettled", value: settled } }),
        },
      });
    }
  }
}
