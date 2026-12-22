/**
 * engine/carry.ts — a session's state as one shim hands it to the next.
 *
 * A shim that lets go of its session (engine/detach.ts) copies everything it
 * knows about it into one file, and the shim that attaches reads the file and
 * goes on from there. The vendor child runs through both.
 *
 * IT IS COPIED ONCE, AT THE CUT. The state is a snapshot of one instant between
 * two vendor messages, and nothing is written while a session merely runs: a
 * shim that crashes closes its end of the holder's socket, which ends the
 * child, so there is never a running child whose state was lost.
 *
 * BOTH BUILDS MUST MEAN THE SAME BY IT. The build expands {@link SessionCarry}
 * with the TypeScript compiler (scripts/carry-shape.mjs) and hashes the
 * expansion with the agent SDK's version; two builds with equal hashes read
 * each other's carries exactly, and two with unequal ones never exchange any
 * (shim.v1 CarryShape). A change to what a field MEANS that leaves its type
 * alone is not seen by the compiler: it raises {@link CARRY_MEANING}.
 *
 * NODE'S STRUCTURED SERIALIZATION IS THE CODEC, because the state is Maps, Sets
 * and bigints whose values share objects (the turn in the send slot is the same
 * object a join waits on), and it keeps all of that. It keeps no class and no
 * function, which the shape generator refuses.
 */
import { randomUUID } from "node:crypto";
import fs from "node:fs";
import path from "node:path";
import v8 from "node:v8";
import type { CarriedFold } from "../convert/fold.js";
import type { CompactionTracker } from "../convert/session-updates.js";
import type { SkillFiles } from "../convert/command-catalog.js";
import type { conversationv1 } from "../proto.js";
import type { HeldChildCut } from "../sdk/held-child.js";
import type { SlashCommandLike } from "../sdk/types.js";
import type { carryAgentBinary } from "../build-identity.js";
import type { CompactionFigures } from "./compaction.js";
import type { LiveWorkTable, ShellRunStarts } from "./detached.js";
import type { LastChange } from "./fold-context.js";
import type { ForegroundUnitTable } from "./foreground.js";
import type { ForkPointTracker } from "./fork-point.js";
import { identityDir, type CarriedIdentity } from "./identity.js";
import type { KeepaliveCadence, KeepaliveRewind, KeepaliveScope } from "./keepalive.js";
import type { Measurements } from "./measurements.js";
import type { NetworkResume } from "./network-resume.js";
import type { OpenActivity } from "./open-activity.js";
import type { PeerAdmissions } from "./peer-send.js";
import type { PermissionGate } from "./permission-gate.js";
import type { AutoCompaction, SessionProfile } from "./profile.js";
import type { SessionPushes } from "./pushes.js";
import type { RemoteControl } from "./remote-control.js";
import type { OwnSends } from "./replays.js";
import type { ResponseWait } from "./response-wait.js";
import type { SendLedger } from "./sends.js";
import type { SkillSetWatch } from "./skill-watch.js";
import type { Join, RemotePrompt } from "./session.js";
import type { OpenTurn, TurnEngine } from "./turn.js";
import type { RateLimitReading, VendorErrorRetry } from "./vendor-error-retry.js";

/** Raised by hand when a carried field comes to mean something else under the same type. */
export const CARRY_MEANING = 1;

/** Replaced by the bundler with this build's shape (build.mjs); undeclared when the sources run unbundled. */
declare const AGENT_REPL_CARRY_SHAPE: string | undefined;

/** The shape this build writes and reads, or absence when it was never bundled. */
export function carryShape(): string | undefined {
  return typeof AGENT_REPL_CARRY_SHAPE === "undefined" ? undefined : AGENT_REPL_CARRY_SHAPE;
}

/** What each stateful part of the session answers from its own `carry`. */
export interface CarriedParts {
  readonly pushes: ReturnType<SessionPushes["carry"]>;
  readonly live: ReturnType<LiveWorkTable["carry"]>;
  readonly shellRunStarts: ReturnType<ShellRunStarts["carry"]>;
  readonly foreground: ReturnType<ForegroundUnitTable["carry"]>;
  readonly openActivity: ReturnType<OpenActivity["carry"]>;
  readonly rewind: ReturnType<KeepaliveRewind["carry"]>;
  readonly forkPoints: ReturnType<ForkPointTracker["carry"]>;
  readonly keepaliveScope: ReturnType<KeepaliveScope["carry"]>;
  readonly cadence: ReturnType<KeepaliveCadence["carry"]>;
  readonly measurements: ReturnType<Measurements["carry"]>;
  readonly sends: ReturnType<SendLedger["carry"]>;
  readonly responseWait: ReturnType<ResponseWait["carry"]>;
  readonly ownSends: ReturnType<OwnSends["carry"]>;
  readonly remoteControl: ReturnType<RemoteControl["carry"]>;
  readonly peerAdmissions: ReturnType<PeerAdmissions["carry"]>;
  readonly networkResume: ReturnType<NetworkResume["carry"]>;
  readonly vendorErrorRetry: ReturnType<VendorErrorRetry["carry"]>;
  readonly skillWatch: ReturnType<SkillSetWatch["carry"]>;
  readonly gate: ReturnType<PermissionGate["carry"]>;
  readonly turns: ReturnType<TurnEngine["carry"]>;
  readonly liveCompaction: ReturnType<CompactionTracker["carry"]>;
  readonly fold: CarriedFold;
}

/** What the engine itself holds about the session, field for field as `createEngine` names it. */
export interface CarriedEngine {
  readonly bridgeOwedToNetwork: boolean;
  readonly remotePromptsWaiting: RemotePrompt[];
  readonly skillsStale: conversationv1.SessionSkillsChanged | undefined;
  readonly recordedOriginalVendorSessionId: string | undefined;
  readonly open: OpenTurn | undefined;
  readonly adopted: OpenTurn | undefined;
  readonly joins: Join[];
  readonly failedCompactionError: string | undefined;
  readonly stopConcluded: ReadonlySet<string>;
  readonly lastRollbackSettled: conversationv1.SessionRollbackSettled | undefined;
  readonly rolledBackTurns: ReadonlySet<string>;
  readonly inheritedBooks: readonly conversationv1.AgentId[];
  readonly effectiveModel: string;
  readonly profile: SessionProfile;
  readonly autoCompaction: AutoCompaction;
  readonly permissionMode: conversationv1.AgentPermissionMode;
  readonly modelCatalog: conversationv1.ModelOption[];
  readonly workspaceName: string;
  readonly announcedStart: conversationv1.SessionStarted;
  readonly keepaliveCount: number;
  readonly vendorStderrTail: string;
  readonly coldCompactionFigures: CompactionFigures | undefined;
  readonly coldCompactionRequestedModel: string;
  readonly announcedAgents: ReadonlySet<string>;
  readonly lastChange: LastChange | undefined;
  readonly converterDegraded: { droppedCount: number } | undefined;
  readonly converterDefectThisTurn: boolean;
  readonly catalogCommands: readonly SlashCommandLike[] | undefined;
  readonly catalogSkillFiles: SkillFiles;
  readonly rateLimitReadings: ReadonlyMap<string, RateLimitReading>;
  readonly lastMainRecordMs: number;
  readonly lastLevelKey: string | undefined;
  readonly vendorBusy: boolean;
  readonly servedVendorBusyLast: boolean | undefined;
}

/** Everything one shim hands the next about a session. */
export interface SessionCarry {
  readonly identity: CarriedIdentity;
  readonly engine: CarriedEngine;
  readonly parts: CarriedParts;
  /** The running child's own version, as it stated it (build-identity.ts). */
  readonly agentBinary: ReturnType<typeof carryAgentBinary>;
}

/** A carry with the child it belongs to, as the file holds it. */
export interface CarryFile {
  readonly shape: string;
  readonly session: SessionCarry;
  readonly cut: HeldChildCut;
}

/** The bytes of SESSION at this instant: nothing the session does later changes them. */
export function copyCarry(session: SessionCarry): Buffer {
  return v8.serialize(session);
}

/** Where the carries of a workspace's session are written. */
function carryDir(stateDir: string, workspaceKey: string): string {
  return path.join(identityDir(stateDir, workspaceKey), "carry");
}

/**
 * Write the copied SESSION and the CUT child as one file only this user reads,
 * and answer where. Atomic, so a reader finds a whole carry or none.
 */
export function writeCarry(
  where: { readonly stateDir: string; readonly workspaceKey: string },
  shape: string,
  session: Buffer,
  cut: HeldChildCut,
): string {
  const dir = carryDir(where.stateDir, where.workspaceKey);
  fs.mkdirSync(dir, { recursive: true, mode: 0o700 });
  const file = path.join(dir, `${randomUUID()}.carry`);
  const temporary = `${file}.tmp`;
  fs.writeFileSync(temporary, v8.serialize({ shape, session, cut }), { mode: 0o600 });
  fs.renameSync(temporary, file);
  return file;
}

/** Why a carry could not be taken over, with the child it names when it could be read that far. */
export class CarryUnreadableError extends Error {
  constructor(
    message: string,
    readonly cut: HeldChildCut | undefined,
    options?: ErrorOptions,
  ) {
    super(message, options);
    this.name = "CarryUnreadableError";
  }
}

/**
 * Read FILE and remove it: a carry is good for one attach. SHAPE is this
 * build's own. Throws {@link CarryUnreadableError} for one that is missing,
 * torn, or of another shape.
 */
export function takeCarry(file: string, shape: string | undefined): CarryFile {
  let held: { shape: string; session: Uint8Array; cut: HeldChildCut };
  try {
    held = v8.deserialize(fs.readFileSync(file)) as typeof held;
  } catch (err) {
    throw new CarryUnreadableError(`the carry ${file} could not be read: ${err instanceof Error ? err.message : String(err)}`, undefined, { cause: err });
  }
  fs.rmSync(file, { force: true });
  if (held.shape !== shape) {
    // THE DAEMON ASKED BOTH SHIMS FIRST, so this is a defect in the swap.
    throw new CarryUnreadableError(`the carry is of shape ${held.shape}, and this build reads ${shape ?? "none"}`, held.cut);
  }
  return { shape: held.shape, session: v8.deserialize(held.session) as SessionCarry, cut: held.cut };
}

/** Remove every carry of a workspace: none is good once another start holds the workspace. Answers how many. */
export function dropCarries(stateDir: string, workspaceKey: string): number {
  const dir = carryDir(stateDir, workspaceKey);
  let entries: string[];
  try {
    entries = fs.readdirSync(dir);
  } catch (err) {
    if ((err as NodeJS.ErrnoException).code === "ENOENT") return 0;
    throw err;
  }
  for (const entry of entries) fs.rmSync(path.join(dir, entry), { force: true });
  return entries.length;
}

/** The file naming the workspace's running child (sdk/held-child.ts, `heldChildRecord`). */
export function heldChildFile(stateDir: string, workspaceKey: string): string {
  return path.join(identityDir(stateDir, workspaceKey), "held-child.json");
}
