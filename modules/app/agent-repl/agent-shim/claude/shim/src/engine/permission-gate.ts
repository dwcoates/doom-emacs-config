/**
 * engine/permission-gate.ts — `canUseTool`, and everything it owes.
 *
 * RESPONSIBILITY. Turn the vendor's `canUseTool` callback into an
 * `AgentPermission` (a gate on a tool call) or an `AgentQuestion` (an
 * AskUserQuestion), carry the consumer's decision back, and resolve the pending
 * promise.
 *
 * CALLBACK LIVENESS IS A HARD OBLIGATION. Every teardown path — interrupt,
 * KillTurn, KillSession, query death, SDK abort — resolves ALL pending
 * permission callbacks (as denied) BEFORE proceeding. An unresolved
 * `canUseTool` promise wedges the vendor process: it is waiting for an answer
 * that will never come, and nothing else can proceed past it.
 *
 * THE ANSWER BOUNDARY, UNDONE. The question tool keys answers by question TEXT
 * and comma-joins multi-selects (verified in the corpus: `toolUseResult.answers`
 * is `{ "<question text>": "<label>" }`). The shim undoes both here using the
 * ECHOED VALUES, validated against the pending callback it already holds — no
 * new state is introduced to do it. FREE-TEXT RESIDUE: whatever remains of the
 * joined answer string after every validated label is removed IS the typed free
 * text, so the SERIALIZATION here is that rule's inverse — the chosen labels in
 * order, then the free text, joined by `, `.
 *
 * AN ECHO THAT DOES NOT MATCH IS `UpdateAgentAnswerMismatch`, never a guess: a
 * mismatched echo means the consumer answered a question the shim is not
 * holding, and choosing an option on the user's behalf is the one outcome a
 * permission gate must never produce.
 *
 * AN ASK THE VENDOR WITHDRAWS (2026-10-31, Remote Control). With the session's
 * bridge on, the vendor poses every ask to claude.ai as well as here, and when
 * claude.ai answers first it withdraws the ask from this host (a
 * `control_cancel_request`, which the SDK turns into the abort of the signal
 * it handed `canUseTool`). The vendor withdraws an ask the same way when the
 * turn is INTERRUPTED (a stop from the phone, or any interrupt the shim did not
 * make), and the SDK aborts every signal when the query ends. The abort itself
 * says none of which, so THE RULE is:
 *   - Remote Control OFF: the abort is not read at all. Nothing can answer
 *     elsewhere, and every interrupt and every end of the query the shim makes
 *     stands the gate down first (`standDown`), so the ask stands until it is
 *     answered here or stood down, exactly as before the bridge existed.
 *   - Remote Control ON: the ask is WITHDRAWN. It is taken out of the asks this
 *     host can answer (a late local answer is refused `no_open_ask`), its
 *     callback is released, and its settlement waits for the vendor's next word
 *     about it: the gated call running (its `tool_progress`, or a `tool_result`
 *     that is not an error), the asking agent speaking again, or its turn
 *     ending other than by a user stop each say it was ANSWERED REMOTELY
 *     (`AgentPermissionSuccess.answered_remotely`, or for a question
 *     `AgentQuestionSuccess.answered_remotely`); the turn ending by a user
 *     stop says it was cut by the INTERRUPT, settled as the stand-down's
 *     denial. A stand-down settles it as one too. No interrupt is ever reported
 *     as an answer from claude.ai, because an interrupted turn says nothing
 *     more before its stop.
 */
import { create, equals } from "@bufbuild/protobuf";
import { bindLog } from "../log.js";
import { conversationv1 } from "../proto.js";
import { settledAt } from "../convert/entries.js";
import {
  abandonedPermissionDecision,
  abandonedQuestionOutcome,
  permissionSettle,
  questionSettle,
} from "../convert/ask-settles.js";
import { permissionId, questionId, toolCallActivityId } from "../convert/ids.js";
import { permissionUpsertKey, questionUpsertKey } from "../store/keys.js";
import { isUserStop } from "../convert/terminals.js";
import type { PersistEntry } from "../store/persistence.js";
import { updateEntry } from "../store/update-entry.js";
import { denyResult, givenReason } from "./deny-result.js";
import type { PermissionModeLike, PermissionResultLike, PermissionUpdateLike, SdkMessage } from "../sdk/types.js";
import { spawningCallOfMessage } from "../convert/fold-context.js";

const LOGGER = bindLog("shim.engine.permission-gate", { component: "shim-engine-permission", operation: "shim.engine.permission" });

/** The vendor's name for the one tool that is a question rather than an act. */
export const ASK_USER_QUESTION_TOOL = "AskUserQuestion";

/** How a joined multi-select answer is spelled, in both directions. */
const ANSWER_JOIN = ", ";

/**
 * How many denied calls are remembered.
 *
 * The memory exists only for the `tool_result` that arrives immediately after
 * a denial, so it has to outlive one message and nothing more; the bound is
 * what keeps it from becoming a second history of the session.
 */
const DENIED_MEMORY = 256;

// ---------------------------------------------------------------------------
// permission mode, both ways
// ---------------------------------------------------------------------------

/**
 * THE MODE A SESSION RUNS UNDER WHEN NOTHING STATES ONE (owner ruling
 * 2026-09-14: "the default permission mode should be auto for the SDK/shim").
 *
 * NOT the vendor's `default`. `auto` keeps the gate — a classifier decides
 * each ask rather than the user — so choosing it as the unstated mode drops no
 * consent; `default` remains a mode the vendor can REPORT, and both conversion
 * tables below carry it, but this shim never picks it for anyone.
 */
export const DEFAULT_PERMISSION_MODE: PermissionModeLike = "auto";

/** The vendor's mode word for a wire mode. Total: the two vocabularies are 1:1. */
export function toVendorPermissionMode(mode: conversationv1.AgentPermissionMode): PermissionModeLike {
  switch (mode.mode.case) {
    case "default":
      return "default";
    case "acceptEdits":
      return "acceptEdits";
    case "bypass":
      return "bypassPermissions";
    case "plan":
      return "plan";
    case "dontAsk":
      return "dontAsk";
    case "auto":
      return "auto";
    default: {
      // An unset oneof never reaches here: validate/ refuses it at the wire.
      throw new Error("shim permission gate: a permission mode with no arm set cannot be sent to the vendor");
    }
  }
}

/** The wire mode for a vendor mode word. */
export function fromVendorPermissionMode(mode: PermissionModeLike): conversationv1.AgentPermissionMode {
  const arm = (): conversationv1.AgentPermissionMode["mode"] => {
    switch (mode) {
      case "default":
        return { case: "default", value: create(conversationv1.AgentPermissionModeDefaultSchema, {}) };
      case "acceptEdits":
        return { case: "acceptEdits", value: create(conversationv1.AgentPermissionModeAcceptEditsSchema, {}) };
      case "bypassPermissions":
        return { case: "bypass", value: create(conversationv1.AgentPermissionModeBypassSchema, {}) };
      case "plan":
        return { case: "plan", value: create(conversationv1.AgentPermissionModePlanSchema, {}) };
      case "dontAsk":
        return { case: "dontAsk", value: create(conversationv1.AgentPermissionModeDontAskSchema, {}) };
      case "auto":
        return { case: "auto", value: create(conversationv1.AgentPermissionModeAutoSchema, {}) };
    }
  };
  return create(conversationv1.AgentPermissionModeSchema, { mode: arm() });
}

// ---------------------------------------------------------------------------
// standing permissions, as a typed echo token
// ---------------------------------------------------------------------------

const DESTINATIONS: Record<string, conversationv1.AgentPermissionDestination> = {
  userSettings: conversationv1.AgentPermissionDestination.USER_SETTINGS,
  projectSettings: conversationv1.AgentPermissionDestination.PROJECT_SETTINGS,
  localSettings: conversationv1.AgentPermissionDestination.LOCAL_SETTINGS,
  session: conversationv1.AgentPermissionDestination.SESSION,
  cliArg: conversationv1.AgentPermissionDestination.CLI_ARG,
};

const BEHAVIORS: Record<string, conversationv1.AgentPermissionBehavior> = {
  allow: conversationv1.AgentPermissionBehavior.ALLOW,
  deny: conversationv1.AgentPermissionBehavior.DENY,
  ask: conversationv1.AgentPermissionBehavior.ASK,
};

function rules(values: readonly { toolName: string; ruleContent?: string }[]): conversationv1.AgentPermissionRule[] {
  return values.map((rule) =>
    create(conversationv1.AgentPermissionRuleSchema, {
      toolName: rule.toolName,
      ...(rule.ruleContent === undefined ? {} : { ruleContent: rule.ruleContent }),
    }),
  );
}

/**
 * The vendor's offered standing grants, as the typed token the daemon echoes.
 *
 * TYPED, NOT OPAQUE: the consumer must be able to SAY what a standing grant
 * would do ("always allow Bash(git status)") without the shim shipping a blob
 * it would then have to parse back.
 */
export function toStanding(
  suggestions: readonly PermissionUpdateLike[],
): conversationv1.AgentPermissionStanding {
  return create(conversationv1.AgentPermissionStandingSchema, {
    changes: suggestions.map((suggestion) => {
      const destination = DESTINATIONS[suggestion.destination] ?? conversationv1.AgentPermissionDestination.UNSPECIFIED;
      switch (suggestion.type) {
        case "addRules":
          return create(conversationv1.AgentPermissionChangeSchema, {
            destination,
            change: {
              case: "addRules",
              value: create(conversationv1.AgentPermissionRulesAddedSchema, {
                rules: rules(suggestion.rules),
                behavior: BEHAVIORS[suggestion.behavior] ?? conversationv1.AgentPermissionBehavior.UNSPECIFIED,
              }),
            },
          });
        case "replaceRules":
          return create(conversationv1.AgentPermissionChangeSchema, {
            destination,
            change: {
              case: "replaceRules",
              value: create(conversationv1.AgentPermissionRulesReplacedSchema, {
                rules: rules(suggestion.rules),
                behavior: BEHAVIORS[suggestion.behavior] ?? conversationv1.AgentPermissionBehavior.UNSPECIFIED,
              }),
            },
          });
        case "removeRules":
          return create(conversationv1.AgentPermissionChangeSchema, {
            destination,
            change: {
              case: "removeRules",
              value: create(conversationv1.AgentPermissionRulesRemovedSchema, {
                rules: rules(suggestion.rules),
                behavior: BEHAVIORS[suggestion.behavior] ?? conversationv1.AgentPermissionBehavior.UNSPECIFIED,
              }),
            },
          });
        case "setMode":
          return create(conversationv1.AgentPermissionChangeSchema, {
            destination,
            change: {
              case: "setMode",
              value: create(conversationv1.AgentPermissionModeSetSchema, {
                mode: fromVendorPermissionMode(suggestion.mode),
              }),
            },
          });
        case "addDirectories":
          return create(conversationv1.AgentPermissionChangeSchema, {
            destination,
            change: {
              case: "addDirectories",
              value: create(conversationv1.AgentPermissionDirectoriesAddedSchema, {
                directories: [...suggestion.directories],
              }),
            },
          });
        case "removeDirectories":
          return create(conversationv1.AgentPermissionChangeSchema, {
            destination,
            change: {
              case: "removeDirectories",
              value: create(conversationv1.AgentPermissionDirectoriesRemovedSchema, {
                directories: [...suggestion.directories],
              }),
            },
          });
      }
    }),
  });
}

const VENDOR_DESTINATIONS: Record<number, PermissionUpdateLike["destination"]> = {
  [conversationv1.AgentPermissionDestination.USER_SETTINGS]: "userSettings",
  [conversationv1.AgentPermissionDestination.PROJECT_SETTINGS]: "projectSettings",
  [conversationv1.AgentPermissionDestination.LOCAL_SETTINGS]: "localSettings",
  [conversationv1.AgentPermissionDestination.SESSION]: "session",
  [conversationv1.AgentPermissionDestination.CLI_ARG]: "cliArg",
};

const VENDOR_BEHAVIORS: Record<number, "allow" | "deny" | "ask"> = {
  [conversationv1.AgentPermissionBehavior.ALLOW]: "allow",
  [conversationv1.AgentPermissionBehavior.DENY]: "deny",
  [conversationv1.AgentPermissionBehavior.ASK]: "ask",
};

/** The echoed standing token, back in the vendor's own vocabulary. */
export function fromStanding(
  standing: conversationv1.AgentPermissionStanding,
): PermissionUpdateLike[] {
  const updates: PermissionUpdateLike[] = [];
  for (const change of standing.changes) {
    const destination = VENDOR_DESTINATIONS[change.destination];
    if (destination === undefined) {
      throw new Error(
        `shim permission gate: standing change names destination ${String(change.destination)}, which has no vendor spelling`,
      );
    }
    const ruleValues = (
      list: readonly conversationv1.AgentPermissionRule[],
    ): { toolName: string; ruleContent?: string }[] =>
      list.map((rule) => ({
        toolName: rule.toolName,
        ...(rule.ruleContent === undefined ? {} : { ruleContent: rule.ruleContent }),
      }));
    switch (change.change.case) {
      case "addRules":
        updates.push({
          type: "addRules",
          destination,
          rules: ruleValues(change.change.value.rules),
          behavior: VENDOR_BEHAVIORS[change.change.value.behavior] ?? "ask",
        });
        break;
      case "replaceRules":
        updates.push({
          type: "replaceRules",
          destination,
          rules: ruleValues(change.change.value.rules),
          behavior: VENDOR_BEHAVIORS[change.change.value.behavior] ?? "ask",
        });
        break;
      case "removeRules":
        updates.push({
          type: "removeRules",
          destination,
          rules: ruleValues(change.change.value.rules),
          behavior: VENDOR_BEHAVIORS[change.change.value.behavior] ?? "ask",
        });
        break;
      case "setMode": {
        const mode = change.change.value.mode;
        if (mode === undefined) {
          throw new Error("shim permission gate: a set_mode standing change carries no mode");
        }
        updates.push({ type: "setMode", destination, mode: toVendorPermissionMode(mode) });
        break;
      }
      case "addDirectories":
        updates.push({ type: "addDirectories", destination, directories: [...change.change.value.directories] });
        break;
      case "removeDirectories":
        updates.push({ type: "removeDirectories", destination, directories: [...change.change.value.directories] });
        break;
      default:
        throw new Error("shim permission gate: a standing change carries no arm");
    }
  }
  return updates;
}

// ---------------------------------------------------------------------------
// the question batch, both ways
// ---------------------------------------------------------------------------

interface AskedQuestionInput {
  question?: unknown;
  header?: unknown;
  multiSelect?: unknown;
  options?: unknown;
}

/**
 * The batch, read from the tool's own input.
 *
 * Read FIELD BY FIELD rather than cast: the input is a `Record<string,
 * unknown>` at the SDK boundary, and a batch built from an input that does not
 * have the shape would be a question nobody asked.
 */
export function toQuestionBatch(input: Record<string, unknown>): conversationv1.AgentQuestionBatch {
  const raw = input.questions;
  if (!Array.isArray(raw)) {
    throw new Error("shim permission gate: AskUserQuestion input carries no `questions` array");
  }
  return create(conversationv1.AgentQuestionBatchSchema, {
    questions: raw.map((entry) => {
      const asked = entry as AskedQuestionInput;
      if (typeof asked.question !== "string" || typeof asked.header !== "string") {
        throw new Error("shim permission gate: an asked question carries no question text or header");
      }
      const options = Array.isArray(asked.options) ? asked.options : [];
      const built = options.map((option) => {
        const value = option as { label?: unknown; description?: unknown; preview?: unknown };
        if (typeof value.label !== "string" || typeof value.description !== "string") {
          throw new Error("shim permission gate: a question option carries no label or description");
        }
        return create(conversationv1.AgentQuestionOptionSchema, {
          label: create(conversationv1.AgentQuestionOptionLabelSchema, { label: value.label }),
          description: value.description,
          ...(typeof value.preview === "string" ? { preview: value.preview } : {}),
        });
      });
      return create(conversationv1.AgentQuestionAskedSchema, {
        question: create(conversationv1.AgentQuestionTextSchema, { text: asked.question }),
        header: asked.header,
        choices:
          asked.multiSelect === true
            ? { case: "multiSelect", value: create(conversationv1.AgentQuestionMultiSelectSchema, { options: built }) }
            : { case: "singleSelect", value: create(conversationv1.AgentQuestionSingleSelectSchema, { options: built }) },
      });
    }),
  });
}

/**
 * The answers, in the vendor's own form: keyed by question TEXT, multi-selects
 * comma-joined, the free text last.
 *
 * The inverse of the free-text-residue rule, so a round trip through the vendor
 * and back through the residue rule reproduces exactly what was answered.
 */
export function toVendorAnswers(
  answers: conversationv1.AgentQuestionAnswers,
): Record<string, string> {
  const serialized: Record<string, string> = {};
  for (const selection of answers.answers) {
    const text = selection.question?.text;
    if (text === undefined || text === "") {
      throw new Error("shim permission gate: an answer names no question");
    }
    const parts = selection.chosen.map((choice) => choice.label?.label ?? "");
    if (selection.freeText !== undefined && selection.freeText.text !== "") {
      parts.push(selection.freeText.text);
    }
    serialized[text] = parts.join(ANSWER_JOIN);
  }
  return serialized;
}

/**
 * Check an echo against the batch the shim is holding.
 *
 * Every answered question must BE one of the asked ones, and every chosen label
 * must be one of that question's options. A free text is always legal: it is by
 * definition what was not an option.
 */
export function validateAnswers(
  batch: conversationv1.AgentQuestionBatch,
  answers: conversationv1.AgentQuestionAnswers,
): string | undefined {
  for (const selection of answers.answers) {
    const text = selection.question?.text ?? "";
    const asked = batch.questions.find((question) => question.question?.text === text);
    if (asked === undefined) return `no question with the text ${JSON.stringify(text)} is open`;
    const options =
      asked.choices.case === "multiSelect"
        ? asked.choices.value.options
        : asked.choices.case === "singleSelect"
          ? asked.choices.value.options
          : [];
    const labels = new Set(options.map((option) => option.label?.label ?? ""));
    for (const choice of selection.chosen) {
      const label = choice.label?.label ?? "";
      if (!labels.has(label)) {
        return `${JSON.stringify(label)} is not an option of ${JSON.stringify(text)}`;
      }
    }
    if (asked.choices.case === "singleSelect" && selection.chosen.length > 1) {
      return `${JSON.stringify(text)} is single-select but ${selection.chosen.length} options were chosen`;
    }
  }
  return undefined;
}

// ---------------------------------------------------------------------------
// the gate itself
// ---------------------------------------------------------------------------

/** What the gate needs from the session around it. */
interface PermissionGateDeps {
  /** The book a gate frame lands on when the vendor named no agent. */
  mainAgentId(): conversationv1.AgentId;
  /**
   * The minted AgentId behind a vendor `agentID`, or undefined when this
   * session has never announced that agent.
   *
   * A DETACHED SUBAGENT RAISES ITS OWN GATED CALL, and `canUseTool` carries its
   * `agentID`. Writing that ask on the main agent's book put a subagent's
   * question in front of the wrong conversation.
   *
   * SYNCHRONOUS WHEN THIS PROCESS KNOWS, A PROMISE ONLY WHEN IT MUST ASK THE
   * STORE (an agent whose spawn it never saw). The ordinary ask is registered
   * in the same tick it arrives, exactly as before; only the rare one waits.
   */
  agentFor(vendorAgentId: string): conversationv1.AgentId | undefined | Promise<conversationv1.AgentId | undefined>;
  /** Record a frame. Enqueued, never awaited: the vendor is blocked on us. */
  persist(entries: PersistEntry[]): void;
  /**
   * True when the keep-alive produced an ask raised on `agentId`'s book: the
   * running vendor turn for the main agent, the keep-alive's own spawn for a
   * subagent. A backgrounded subagent asking while a keep-alive runs is a real
   * question.
   */
  keepalive(agentId: conversationv1.AgentId): boolean;
  /**
   * The turn an ask raised on `agentId`'s book belongs to, under the same
   * attribution as {@link keepalive}; undefined when it belongs to none.
   */
  turn(agentId: conversationv1.AgentId): conversationv1.TurnId | undefined;
  readonly nowMs: () => number;
  /** A standing grant carried a mode change; the session restates it authoritatively. */
  onPermissionModeSet(mode: conversationv1.AgentPermissionMode): void;
  /**
   * An ask that is not the keep-alive's just opened and BLOCKS the vendor: the
   * session takes back every prompt still waiting to join the running turn
   * (conversation.v1.SessionJoinWithdrawn). Told synchronously, the moment the
   * ask registers and before its start frame is recorded.
   */
  onAskOpened(): void;
  /**
   * True while the open turn is one no user attends: a merge's remediation
   * of its own conflicts or failing tests, or a deploy's prompt hook
   * ({@link UNATTENDED_ORIGINS}). Every
   * ask raised then is denied at once, never opened.
   */
  unattended(): boolean;
  /**
   * Whether the session's Remote Control bridge is on (engine/remote-control.ts):
   * only then can an ask be answered on claude.ai, so only then is the vendor
   * withdrawing an ask read at all (see the file comment).
   */
  remoteControl(): boolean;
}

/**
 * What a withdrawn ask's callback is released with. The vendor has stopped
 * waiting on this host by then, so nothing reads it; it exists only so the
 * promise the SDK holds settles.
 */
const WITHDRAWN_ANSWER = "the ask was withdrawn: it was answered on claude.ai, or its turn was interrupted";

/** The denial a withdrawn ask is settled with when its turn was interrupted. */
const INTERRUPTED_ASK = "the turn was interrupted before the ask was answered";

/**
 * The denial an ask raised in an unattended turn answers with. THE QUEUE WAITS
 * ON NO ONE: a merge's remediation turn runs while every merge behind it waits,
 * and an ask opened there stood the whole queue still on a user who was not
 * watching (2026-10-25: a test-repair turn asked whether it might restore one
 * line, and nothing landed for an hour and a half).
 */
/** How a stand-down settles the asks it resolves (see {@link PermissionGate.standDown}). */
export type StandDownHow = "denied" | "abandoned";

/** The settle a question takes when the session that asked it is ending. */
const ABANDONED_QUESTION = Symbol("abandoned");

/**
 * The settle a question takes when claude.ai answered it through the Remote
 * Control bridge: the vendor relays no answers, so only where it was answered
 * is stated.
 */
const REMOTE_QUESTION = Symbol("answered remotely");

/** A question settle's outcome: the answers, nobody answering, abandoned, or answered on claude.ai. */
function questionOutcome(
  answers: conversationv1.AgentQuestionAnswers | undefined | typeof ABANDONED_QUESTION | typeof REMOTE_QUESTION,
): conversationv1.AgentQuestionSuccess["outcome"] {
  if (answers === ABANDONED_QUESTION) return abandonedQuestionOutcome();
  if (answers === REMOTE_QUESTION) {
    return { case: "answeredRemotely", value: create(conversationv1.AgentQuestionAnsweredRemotelySchema, {}) };
  }
  if (answers === undefined) {
    return { case: "unanswered", value: create(conversationv1.AgentQuestionUnansweredSchema, {}) };
  }
  return { case: "answered", value: answers };
}

export const UNATTENDED_DENIAL =
  "No one is available to answer: this turn is a merge queue remediation or deploy hook and runs unattended while the queue waits on it. Decide on your own judgement, or give up the attempt and say why.";

export interface PendingBase {
  readonly toolUseId: string;
  readonly agentId: conversationv1.AgentId;
  /** Whether a keep-alive raised it on the main agent: such an ask is never served. */
  readonly keepalive: boolean;
  readonly resolve: (result: PermissionResultLike) => void;
}

export interface PendingQuestion extends PendingBase {
  readonly kind: "question";
  /** The ask exactly as its start frame carried it. */
  readonly ask: conversationv1.AgentQuestion;
  readonly batch: conversationv1.AgentQuestionBatch;
  readonly input: Record<string, unknown>;
  readonly startedAtMs: number;
}

export interface PendingPermission extends PendingBase {
  readonly kind: "permission";
  /** The ask exactly as its start frame carried it. */
  readonly ask: conversationv1.AgentPermission;
  readonly toolName: string;
  readonly offeredStanding?: conversationv1.AgentPermissionStanding;
  readonly startedAtMs: number;
}

type Pending = PendingQuestion | PendingPermission;

/** A pending ask without its callback, which cannot leave the process that holds it. */
export type CarriedAsk = Omit<PendingQuestion, "resolve"> | Omit<PendingPermission, "resolve">;

function carriedAsk({ resolve: _process, ...ask }: Pending): CarriedAsk {
  return ask;
}

/** Why an answer or decision could not be applied. */
type AnswerOutcome = "delivered" | "no_open_ask" | "answer_mismatch";

/**
 * The one vendor gate.
 *
 * Every tool passes through it, and AskUserQuestion is a tool riding the same
 * gate. Mechanism shared, meaning not: a QUESTION's "allow" is answer
 * transport; a PERMISSION's allow IS consent.
 */
export class PermissionGate {
  private readonly pendingByToolUse = new Map<string, Pending>();
  /**
   * The answers of asks carried from the shim before this one ({@link adopt}),
   * by tool use, until the vendor puts each ask to this shim again. An answer
   * given before then waits here for the call it answers.
   */
  private readonly rejoining = new Map<string, Promise<PermissionResultLike>>();
  /** Each pending ask's release of its listener on the signal the vendor handed it. */
  private readonly unlisten = new Map<string, () => void>();
  /**
   * The asks the vendor withdrew while Remote Control was on, waiting for the
   * vendor's next word about each to say whether claude.ai answered it or an
   * interrupt cut it (see the file comment). Bounded by the asks the vendor
   * can hold open at once.
   */
  private readonly withdrawnAsks = new Map<string, Pending>();

  /** How many times the gate has stood down, so an ask can tell one spanned it. */
  private standDowns = 0;
  /** The reason the most recent stand-down gave. */
  private lastStandDownReason = "";
  /** How the last stand-down settled its asks, for an ask that opens late into it. */
  private lastStandDownHow: StandDownHow = "denied";

  constructor(private readonly deps: PermissionGateDeps) {}

  /**
   * Whose book this ask belongs on.
   *
   * An `agentID` this session never announced is NEVER dropped: the ask still
   * blocks the vendor and still has to reach somebody, so it lands on the main
   * agent with the vendor's own spelling recorded in the log.
   */
  private bookFor(vendorAgentId: string | undefined): conversationv1.AgentId | Promise<conversationv1.AgentId> {
    if (vendorAgentId === undefined || vendorAgentId === "") return this.deps.mainAgentId();
    const resolved = this.deps.agentFor(vendorAgentId);
    return resolved instanceof Promise
      ? resolved.then((agent) => this.bookOrMain(vendorAgentId, agent))
      : this.bookOrMain(vendorAgentId, resolved);
  }

  /** The resolved book, or the main agent's for an ask nothing could name. */
  private bookOrMain(vendorAgentId: string, resolved: conversationv1.AgentId | undefined): conversationv1.AgentId {
    if (resolved !== undefined) return resolved;
    LOGGER.debug(
      { vendor_agent_id: vendorAgentId },
      "the vendor raised an ask under an agent this session never announced; it lands on the main agent",
    );
    return this.deps.mainAgentId();
  }

  /**
   * Open an ask on its book: at once when the book is known, after the lookup
   * when it is not.
   *
   * A STAND-DOWN DURING THE LOOKUP STILL REACHES THE ASK. `standDown` resolves
   * every REGISTERED ask, and one still resolving its book is not registered
   * yet — left alone it would register after the teardown and block the vendor
   * with nobody left to answer. So an ask whose lookup spanned a stand-down is
   * opened and immediately stood down with that stand-down's reason.
   */
  private openOnBook(
    book: conversationv1.AgentId | Promise<conversationv1.AgentId>,
    toolUseId: string,
    open: (agentId: conversationv1.AgentId) => Promise<PermissionResultLike>,
  ): Promise<PermissionResultLike> {
    if (!(book instanceof Promise)) return open(book);
    const epoch = this.standDowns;
    return book.then((agentId) => {
      const answer = open(agentId);
      if (this.standDowns !== epoch) {
        const pending = this.pendingByToolUse.get(toolUseId);
        if (pending !== undefined) {
          this.release(toolUseId);
          this.standDownOne(pending, this.lastStandDownReason, this.lastStandDownHow);
          LOGGER.info(
            { tool_use_id: toolUseId, reason: this.lastStandDownReason, settled_as: this.lastStandDownHow },
            "an ask whose book was still being resolved when the gate stood down is resolved as denied",
          );
        }
      }
      return answer;
    });
  }

  /** The callback handed to the SDK. */
  readonly canUseTool = async (
    toolName: string,
    input: Record<string, unknown>,
    options: {
      signal: AbortSignal;
      suggestions?: PermissionUpdateLike[];
      blockedPath?: string;
      decisionReason?: string;
      title?: string;
      displayName?: string;
      description?: string;
      toolUseID: string;
      agentID?: string;
      requestId: string;
      matchedAskRule?: { source: string; toolName: string; ruleContent?: string };
    },
  ): Promise<PermissionResultLike> => {
    const carried = this.rejoining.get(options.toolUseID);
    if (carried !== undefined) return this.rejoin(options.toolUseID, carried, options.signal);
    if (this.deps.unattended()) {
      this.noteDenied(options.toolUseID);
      LOGGER.info(
        { tool: toolName, tool_use_id: options.toolUseID },
        "an ask in an unattended merge remediation turn was denied without opening it",
      );
      return denyResult(UNATTENDED_DENIAL);
    }
    return toolName === ASK_USER_QUESTION_TOOL
      ? this.openQuestion(input, options)
      : this.openPermission(toolName, options);
  };

  /**
   * Calls this gate denied, newest last, under a bound.
   *
   * Bounded because it exists only to be consulted by the tool_result that
   * arrives immediately after the denial; the store is the history of the
   * session and this must never become a second one.
   */
  private denied: string[] = [];
  private deniedSet = new Set<string>();

  /**
   * Remember a denial the gate did not make.
   *
   * The vendor's own `permission_denied` records -- a policy rule, or the
   * classifier failing to decide -- never reach an ask here, so the engine
   * relays them from the fold's output. One memory rather than two, because
   * `deniedCall` answers one question and its answer must not depend on which
   * half of the shim happened to see the denial.
   */
  noteVendorDenial(toolUseId: string): void {
    this.noteDenied(toolUseId);
  }

  /** Remember a denial, evicting the oldest once the bound is reached. */
  private noteDenied(toolUseId: string): void {
    if (toolUseId === "" || this.deniedSet.has(toolUseId)) return;
    this.denied.push(toolUseId);
    this.deniedSet.add(toolUseId);
    while (this.denied.length > DENIED_MEMORY) {
      const evicted = this.denied.shift();
      if (evicted !== undefined) this.deniedSet.delete(evicted);
    }
  }

  /** Did this gate deny that call — the fold's `deniedCall`. */
  deniedCall(toolUseId: string): boolean {
    return this.deniedSet.has(toolUseId);
  }

  /** What kind of ask, if any, is open on a call — the fold's `pendingAsk`. */
  pendingAsk(toolUseId: string): { kind: "permission" | "question" } | undefined {
    const pending = this.pendingByToolUse.get(toolUseId);
    return pending === undefined ? undefined : { kind: pending.kind };
  }

  /**
   * The refusal for an answer that names no ask the gate is holding.
   *
   * THE TWO ARMS ARE DIFFERENT FACTS and the daemon acts on them differently.
   * `no_open_ask` means the agent is not waiting on anything of this kind, so
   * there is nothing to answer and nothing to retry. `answer_mismatch` means an
   * ask of this kind IS open and the answer named a different one -- a stale or
   * crossed answer, where the right move is to answer the ask actually in hand.
   * Collapsing the second onto the first told the daemon to stop when it should
   * re-send.
   */
  private unmatchedAnswer(kind: "permission" | "question", id: string): AnswerOutcome {
    if (this.withdrawnAsks.has(id)) {
      // A LATE ANSWER HERE FOR AN ASK THE VENDOR ALREADY WITHDREW: claude.ai
      // answered it first, or its turn was interrupted. Nothing is waiting on
      // this host for it, so nothing is delivered.
      LOGGER.info(
        { ask_kind: kind, ask_id: id },
        "refused a local answer for an ask the vendor withdrew; it was answered on claude.ai or its turn was interrupted",
      );
      return "no_open_ask";
    }
    const openOfKind = [...this.pendingByToolUse.values()].some(
      (pending) => pending.kind === kind,
    );
    LOGGER.debug(
      { ask_kind: kind, ask_id: id, another_open: openOfKind },
      openOfKind
        ? "refused an answer for an unknown ask while another ask of its kind is open"
        : "an answer arrived for an ask that is not open",
    );
    return openOfKind ? "answer_mismatch" : "no_open_ask";
  }

  /** How many asks are blocking the vendor right now. */
  get pendingCount(): number {
    return this.pendingByToolUse.size;
  }

  /**
   * Whether an ask that is not the keep-alive's blocks the vendor right now:
   * a prompt sent to join the running turn is then refused
   * (shim.v1.StartTurnFailure.ask_open), because the vendor would take it in
   * only once the user answered.
   */
  get askOpen(): boolean {
    for (const pending of this.pendingByToolUse.values()) {
      if (!pending.keepalive) return true;
    }
    return false;
  }

  /**
   * Register an ask as blocking the vendor, and tell the session when it is
   * not the keep-alive's. THE ONE PLACE AN ASK OPENS, for both kinds, so no
   * ask can block the vendor without the session hearing of it.
   */
  private register(pending: Pending): void {
    this.pendingByToolUse.set(pending.toolUseId, pending);
    if (!pending.keepalive) this.deps.onAskOpened();
  }

  /**
   * Every ask blocking the vendor right now, in the order they opened, each as
   * its start frame carried it — what a re-announcement states, so a daemon
   * that attaches while the user is being asked stands the gate it was not
   * there to see open. An ask a keep-alive raised is left out, as the
   * keep-alive's turn is.
   */
  openAsks(): conversationv1.SessionOpenAsk[] {
    const asks: conversationv1.SessionOpenAsk[] = [];
    for (const pending of this.pendingByToolUse.values()) {
      if (pending.keepalive) continue;
      asks.push(
        create(conversationv1.SessionOpenAskSchema, {
          agent: pending.agentId,
          ask:
            pending.kind === "question"
              ? { case: "question", value: pending.ask }
              : { case: "permission", value: pending.ask },
        }),
      );
    }
    return asks;
  }

  // -- questions ------------------------------------------------------------

  private openQuestion(
    input: Record<string, unknown>,
    options: { signal: AbortSignal; toolUseID: string; agentID?: string },
  ): Promise<PermissionResultLike> {
    const batch = toQuestionBatch(input);
    const id = questionId(options.toolUseID);
    const startedAtMs = this.deps.nowMs();
    return this.openOnBook(this.bookFor(options.agentID), options.toolUseID, (agentId) =>
      this.openQuestionOn(agentId, input, options, batch, id, startedAtMs),
    );
  }

  private openQuestionOn(
    agentId: conversationv1.AgentId,
    input: Record<string, unknown>,
    options: { signal: AbortSignal; toolUseID: string; agentID?: string },
    batch: conversationv1.AgentQuestionBatch,
    id: conversationv1.AgentQuestionId,
    startedAtMs: number,
  ): Promise<PermissionResultLike> {
    const ask = create(conversationv1.AgentQuestionSchema, {
      id,
      result: {
        case: "start",
        value: create(conversationv1.AgentQuestionStartSchema, {
          batch,
          startedAt: create(conversationv1.AgentActivityStartedAtSchema, { atMs: BigInt(startedAtMs) }),
        }),
      },
    });
    return new Promise<PermissionResultLike>((resolve) => {
      const pending: PendingQuestion = {
        kind: "question",
        toolUseId: options.toolUseID,
        agentId,
        keepalive: this.deps.keepalive(agentId),
        ask,
        batch,
        input,
        startedAtMs,
        resolve,
      };
      this.register(pending);
      this.deps.persist([
        this.entry(agentId, questionUpsertKey(id), options.toolUseID, "agent_frame.update.question.start", {
          case: "question",
          value: ask,
        }),
      ]);
      LOGGER.debug(
        { tool_use_id: options.toolUseID, questions: batch.questions.length },
        "opened a question and BLOCKED the vendor until it is answered",
      );
      this.listenForWithdrawal(pending, options.signal);
    });
  }

  /** The consumer answered. */
  answerQuestion(
    ask: conversationv1.AgentQuestionId,
    answers: conversationv1.AgentQuestionAnswers,
  ): AnswerOutcome {
    const pending = this.pendingByToolUse.get(ask.value);
    if (pending === undefined || pending.kind !== "question") {
      return this.unmatchedAnswer("question", ask.value);
    }
    const problem = validateAnswers(pending.batch, answers);
    if (problem !== undefined) {
      LOGGER.debug(
        { question_id: ask.value, problem },
        "refused an answer whose echo does not match the open question",
      );
      return "answer_mismatch";
    }
    this.release(ask.value);
    this.settleQuestion(pending, answers);
    pending.resolve({
      behavior: "allow",
      updatedInput: { ...pending.input, answers: toVendorAnswers(answers) },
    });
    LOGGER.debug({ question_id: ask.value, answers: answers.answers.length }, "delivered the user's answers to the vendor");
    return "delivered";
  }

  private settleQuestion(
    pending: PendingQuestion,
    answers: conversationv1.AgentQuestionAnswers | undefined | typeof ABANDONED_QUESTION | typeof REMOTE_QUESTION,
  ): void {
    const id = questionId(pending.toolUseId);
    this.deps.persist([
      this.entry(
        pending.agentId,
        questionUpsertKey(id),
        pending.toolUseId,
        "agent_frame.update.question.success",
        // The settle restates the ask's start, so the settled frame alone
        // states how long the user was asked.
        questionSettle(id, pending.batch, settledAt(this.deps.nowMs(), pending.startedAtMs), questionOutcome(answers)),
      ),
    ]);
  }

  // -- permissions ----------------------------------------------------------

  private openPermission(
    toolName: string,
    options: {
      signal: AbortSignal;
      toolUseID: string;
      suggestions?: PermissionUpdateLike[];
      blockedPath?: string;
      decisionReason?: string;
      title?: string;
      displayName?: string;
      description?: string;
      agentID?: string;
      matchedAskRule?: { source: string; toolName: string; ruleContent?: string };
    },
  ): Promise<PermissionResultLike> {
    const id = permissionId(options.toolUseID);
    const startedAtMs = this.deps.nowMs();
    return this.openOnBook(this.bookFor(options.agentID), options.toolUseID, (agentId) =>
      this.openPermissionOn(agentId, toolName, options, id, startedAtMs),
    );
  }

  private openPermissionOn(
    agentId: conversationv1.AgentId,
    toolName: string,
    options: {
      signal: AbortSignal;
      toolUseID: string;
      suggestions?: PermissionUpdateLike[];
      blockedPath?: string;
      decisionReason?: string;
      title?: string;
      displayName?: string;
      description?: string;
      agentID?: string;
      matchedAskRule?: { source: string; toolName: string; ruleContent?: string };
    },
    id: conversationv1.AgentPermissionId,
    startedAtMs: number,
  ): Promise<PermissionResultLike> {
    const offeredStanding =
      options.suggestions === undefined || options.suggestions.length === 0
        ? undefined
        : toStanding(options.suggestions);
    const trigger = permissionTrigger(options);
    const ask = create(conversationv1.AgentPermissionSchema, {
      id,
      gatedCall: toolCallActivityId(options.toolUseID),
      result: {
        case: "start",
        value: create(conversationv1.AgentPermissionStartSchema, {
          // The VENDOR renders the prompt sentence; the shim never writes
          // one of its own, because the vendor's wording is what the user
          // would have seen in the terminal.
          prompt: create(conversationv1.AgentPermissionPromptSchema, {
            title: options.title ?? toolName,
            displayName: options.displayName ?? toolName,
            ...(options.description === undefined ? {} : { description: options.description }),
          }),
          startedAt: create(conversationv1.AgentActivityStartedAtSchema, { atMs: BigInt(startedAtMs) }),
          ...(trigger === undefined ? {} : { trigger }),
          ...(offeredStanding === undefined ? {} : { offeredStanding }),
        }),
      },
    });
    return new Promise<PermissionResultLike>((resolve) => {
      const pending: PendingPermission = {
        kind: "permission",
        toolUseId: options.toolUseID,
        agentId,
        keepalive: this.deps.keepalive(agentId),
        ask,
        toolName,
        startedAtMs,
        resolve,
        ...(offeredStanding === undefined ? {} : { offeredStanding }),
      };
      this.register(pending);
      this.deps.persist([
        this.entry(agentId, permissionUpsertKey(id), options.toolUseID, "agent_frame.update.permission.start", {
          case: "permission",
          value: ask,
        }),
      ]);
      LOGGER.debug(
        { tool_use_id: options.toolUseID, tool_name: toolName, offered_standing: offeredStanding !== undefined },
        "opened a permission gate and BLOCKED the vendor until it is decided",
      );
      this.listenForWithdrawal(pending, options.signal);
    });
  }

  /** The consumer decided. */
  decidePermission(decision: conversationv1.AgentPermissionDecision): AnswerOutcome {
    const askId = decision.ask?.value ?? "";
    const pending = this.pendingByToolUse.get(askId);
    if (pending === undefined || pending.kind !== "permission") {
      return this.unmatchedAnswer("permission", askId);
    }
    switch (decision.decision.case) {
      case "allowed": {
        const scope = decision.decision.value.scope;
        if (scope.case === "standing") {
          const standing = scope.value.standing;
          if (standing === undefined) {
            // warn: a defect because a standing permission decision omitted the standing it grants.
            LOGGER.warn({ permission_id: askId }, "a standing allow carries no standing");
            return "answer_mismatch";
          }
          // THE STANDING IS A TYPED ECHO TOKEN, VALIDATED LIKE ANY OTHER ECHO.
          // The shim already holds the ask it offered, so a grant that is not
          // BYTE-FOR-BYTE the offered standing -- altered rules, an extra
          // set_mode nobody offered, or a standing where the vendor offered
          // none at all -- is a consumer answering a question the shim is not
          // holding. Accepting it would let a caller install permission rules
          // and change the session's mode through a grant the vendor never
          // proposed.
          if (
            pending.offeredStanding === undefined ||
            !equals(conversationv1.AgentPermissionStandingSchema, pending.offeredStanding, standing)
          ) {
            LOGGER.debug(
              {
                permission_id: askId,
                offered: pending.offeredStanding !== undefined,
              },
              "refused a standing grant that does not match the standing this ask offered",
            );
            return "answer_mismatch";
          }
          const updates = fromStanding(standing);
          this.release(askId);
          this.settlePermission(pending, {
            case: "allowed",
            value: create(conversationv1.AgentPermissionAllowedSchema, {
              scope: {
                case: "standing",
                value: create(conversationv1.AgentPermissionAllowedStandingSchema, { standing }),
              },
            }),
          });
          pending.resolve({ behavior: "allow", updatedPermissions: updates });
          for (const change of standing.changes) {
            if (change.change.case === "setMode" && change.change.value.mode !== undefined) {
              // A standing grant that changes the session's mode is a SESSION
              // fact; the consumer learns it authoritatively on WatchSession,
              // not by inferring it from the grant it sent.
              this.deps.onPermissionModeSet(change.change.value.mode);
            }
          }
          LOGGER.debug({ permission_id: askId, scope: "standing" }, "allowed a tool call with a standing grant");
          return "delivered";
        }
        this.release(askId);
        this.settlePermission(pending, {
          case: "allowed",
          value: create(conversationv1.AgentPermissionAllowedSchema, {
            scope: { case: "once", value: create(conversationv1.AgentPermissionAllowedOnceSchema, {}) },
          }),
        });
        pending.resolve({ behavior: "allow" });
        LOGGER.debug({ permission_id: askId, scope: "once" }, "allowed a tool call once");
        return "delivered";
      }
      case "denied": {
        const reason = givenReason(decision.decision.value.message);
        this.release(askId);
        this.settlePermission(pending, {
          case: "denied",
          value: create(conversationv1.AgentPermissionDeniedSchema, {
            by: {
              case: "user",
              value: create(conversationv1.AgentPermissionDeniedByUserSchema, reason === undefined ? {} : { message: reason }),
            },
          }),
        });
        pending.resolve(denyResult(reason));
        LOGGER.debug({ permission_id: askId, reason_given: reason !== undefined }, "denied a tool call by the user");
        return "delivered";
      }
      default:
        // warn: a defect because an arm-less permission decision cannot resolve the vendor callback faithfully.
        LOGGER.warn({ permission_id: askId }, "a permission decision carries no arm");
        return "answer_mismatch";
    }
  }

  private settlePermission(
    pending: PendingPermission,
    decision: conversationv1.AgentPermissionSuccess["decision"],
  ): void {
    // A DENIED TOOL NEVER STARTS, and the vendor still emits a `tool_result`
    // for it -- the deny message IS the result the model sees. Remembering the
    // denial is what lets the fold tell that result apart from a call that ran
    // and failed; the stream carries no `toolDenialKind`, so this is the only
    // signal on this plane.
    if (decision.case === "denied") this.noteDenied(pending.toolUseId);
    const id = permissionId(pending.toolUseId);
    this.deps.persist([
      this.entry(
        pending.agentId,
        permissionUpsertKey(id),
        pending.toolUseId,
        "agent_frame.update.permission.success",
        // The settle restates the ask's start, so the settled frame alone
        // states how long the user was asked.
        permissionSettle(id, toolCallActivityId(pending.toolUseId), settledAt(this.deps.nowMs(), pending.startedAtMs), decision),
      ),
    ]);
  }

  // -- liveness -------------------------------------------------------------

  /**
   * Resolve EVERY pending callback as denied.
   *
   * The first act of every teardown path. An unresolved `canUseTool` promise
   * wedges the vendor process, so this runs before the interrupt, before the
   * query is closed, and before the process exits — never after.
   *
   * HOW THE RECORD SAYS EACH ASK ENDED is the caller's `how`, because only the
   * caller knows whether anything is left to answer:
   *   - `denied`: a stop or a kill of the turn. The session goes on and the
   *     model reads the refusal, so the ask settles as the stand-down's denial.
   *   - `abandoned`: the session or its query is ending. Nothing that asked is
   *     left to hear an answer, so the ask settles abandoned
   *     (`AgentQuestionSuccess.abandoned`, `AgentPermissionSuccess.abandoned`),
   *     and no reader is left standing a card nobody can answer.
   */
  standDown(reason: string, how: StandDownHow): number {
    this.standDowns += 1;
    this.lastStandDownReason = reason;
    this.lastStandDownHow = how;
    const pending = [...this.pendingByToolUse.values()];
    for (const ask of pending) this.release(ask.toolUseId);
    for (const ask of pending) this.standDownOne(ask, reason, how);
    // A WITHDRAWN ASK'S CALLBACK IS ALREADY RELEASED; only its record is owed.
    this.settleWithdrawn(reason, how);
    if (pending.length > 0) {
      LOGGER.info(
        { reason, resolved: pending.length, settled_as: how, ask_ids: pending.map((ask) => ask.toolUseId) },
        "resolved every pending permission callback as denied before teardown",
      );
    }
    return pending.length;
  }

  /** Settle one ask as the stand-down's `how`, and release the vendor. */
  private standDownOne(ask: Pending, reason: string, how: StandDownHow): void {
    this.settleStoodDown(ask, reason, how);
    ask.resolve(denyResult(reason));
  }

  /** Record one stood-down ask as `how` says it ended. */
  private settleStoodDown(ask: Pending, reason: string, how: StandDownHow): void {
    if (how === "abandoned") {
      this.settleAbandoned(ask);
      return;
    }
    this.settleDenied(ask, reason);
  }

  /**
   * Record one ask as ABANDONED: the session or query that asked is ending, so
   * no answer can ever reach it. The one writer of the abandoned arms for an
   * ask this gate held.
   */
  private settleAbandoned(ask: Pending): void {
    if (ask.kind === "question") {
      this.settleQuestion(ask, ABANDONED_QUESTION);
      return;
    }
    this.settlePermission(ask, abandonedPermissionDecision());
  }

  /** Record one ask as denied for `reason`: the stand-down's settlement, without the release. */
  private settleDenied(ask: Pending, reason: string): void {
    if (ask.kind === "question") {
      this.settleQuestion(ask, undefined);
      return;
    }
    this.settlePermission(ask, {
      case: "denied",
      value: create(conversationv1.AgentPermissionDeniedSchema, {
        by: {
          case: "user",
          value: create(conversationv1.AgentPermissionDeniedByUserSchema, { message: reason }),
        },
      }),
    });
  }

  /**
   * Settle every withdrawn ask as denied for `reason`, because the query whose
   * next word would have said how it ended is gone: a stand-down, or the query
   * replaced by a new one (a keep-alive rewind, a rollback's restart).
   */
  settleWithdrawn(reason: string, how: StandDownHow): number {
    const withdrawn = [...this.withdrawnAsks.values()];
    this.withdrawnAsks.clear();
    for (const ask of withdrawn) this.settleStoodDown(ask, reason, how);
    if (withdrawn.length > 0) {
      LOGGER.info(
        { reason, settled: withdrawn.length, settled_as: how },
        "settled every withdrawn ask: the query that would have said how it ended is gone",
      );
    }
    return withdrawn.length;
  }

  // -- the carry --------------------------------------------------------------

  /** The state a detaching shim hands over (engine/carry.ts). */
  carry() {
    return {
      pending: [...this.pendingByToolUse.values()].map(carriedAsk),
      withdrawn: [...this.withdrawnAsks.values()].map(carriedAsk),
      denied: this.denied,
      deniedSet: this.deniedSet,
    };
  }

  /** Take over the state {@link carry} answered in the shim before this one.
   * Each open ask stands exactly as it did and can be answered at once. Its
   * vendor call arrives when the vendor puts the ask to this shim again.
   */
  adopt(carried: ReturnType<PermissionGate["carry"]>): void {
    this.denied = carried.denied;
    this.deniedSet = carried.deniedSet;
    for (const ask of carried.withdrawn) {
      // ITS CALLBACK WAS RELEASED WHEN IT WAS WITHDRAWN; only its record is owed.
      this.withdrawnAsks.set(ask.toolUseId, { ...ask, resolve: () => undefined });
    }
    for (const ask of carried.pending) {
      this.rejoining.set(
        ask.toolUseId,
        new Promise((resolve) => {
          this.pendingByToolUse.set(ask.toolUseId, { ...ask, resolve });
        }),
      );
    }
  }

  /** The vendor put a carried ask to this shim again: its answer is the call's, whenever it is given. */
  private rejoin(
    toolUseId: string,
    answer: Promise<PermissionResultLike>,
    signal: AbortSignal,
  ): Promise<PermissionResultLike> {
    this.rejoining.delete(toolUseId);
    const pending = this.pendingByToolUse.get(toolUseId);
    LOGGER.info(
      { tool_use_id: toolUseId, answered: pending === undefined },
      "the vendor put a carried ask to this shim again; the ask goes on where it stood",
    );
    if (pending !== undefined) this.listenForWithdrawal(pending, signal);
    return answer;
  }

  /**
   * The vendor has put every ask it still waits on to this shim. A carried ask
   * it did not is one it withdrew while no shim was attached.
   */
  rejoined(reason: string): number {
    const gone = [...this.rejoining.keys()];
    this.rejoining.clear();
    for (const toolUseId of gone) {
      const pending = this.pendingByToolUse.get(toolUseId);
      if (pending === undefined) continue;
      this.release(toolUseId);
      this.withdrawnAsks.set(toolUseId, pending);
      LOGGER.info(
        { tool_use_id: toolUseId, ask_kind: pending.kind, reason },
        "the vendor no longer waits on a carried ask: it was withdrawn during the swap, and the vendor's next word about it says how it ended",
      );
    }
    return gone.length;
  }

  // -- withdrawal (Remote Control) --------------------------------------------

  /** Hear the vendor withdraw `pending` (see the file comment). */
  private listenForWithdrawal(pending: Pending, signal: AbortSignal): void {
    if (signal.aborted) {
      this.withdrawn(pending);
      return;
    }
    const onAbort = (): void => {
      this.withdrawn(pending);
    };
    signal.addEventListener("abort", onAbort, { once: true });
    this.unlisten.set(pending.toolUseId, () => {
      signal.removeEventListener("abort", onAbort);
    });
  }

  /** Take `toolUseId` out of the asks this host can answer, and stop hearing its signal. */
  private release(toolUseId: string): void {
    this.pendingByToolUse.delete(toolUseId);
    this.unlisten.get(toolUseId)?.();
    this.unlisten.delete(toolUseId);
  }

  /** The vendor withdrew `pending`: read only while Remote Control is on (see the file comment). */
  private withdrawn(pending: Pending): void {
    if (this.pendingByToolUse.get(pending.toolUseId) !== pending) return;
    const context = { tool_use_id: pending.toolUseId, ask_kind: pending.kind, agent_id: pending.agentId.value };
    if (!this.deps.remoteControl()) {
      LOGGER.debug(
        context,
        "the vendor withdrew an ask while Remote Control is off; nothing answers elsewhere, so the ask stands until it is answered here or stood down",
      );
      return;
    }
    this.release(pending.toolUseId);
    this.withdrawnAsks.set(pending.toolUseId, pending);
    pending.resolve(denyResult(WITHDRAWN_ANSWER));
    LOGGER.info(
      context,
      "the vendor withdrew an ask while Remote Control is on; it was answered on claude.ai or cut by an interrupt, and the vendor's next word about it says which",
    );
  }

  /**
   * One vendor message, read for what it says of each withdrawn ask (see the
   * file comment). Told every message, before the fold, so a settlement lands
   * ahead of the rows that proved it.
   */
  noteVendorMessage(message: SdkMessage): void {
    if (this.withdrawnAsks.size === 0) return;
    const main = this.deps.mainAgentId().value;
    for (const ask of [...this.withdrawnAsks.values()]) {
      const verdict = withdrawalVerdict(ask, message, main);
      if (verdict === undefined) continue;
      this.withdrawnAsks.delete(ask.toolUseId);
      const context = { tool_use_id: ask.toolUseId, ask_kind: ask.kind, evidence: verdict.evidence };
      if (verdict.how === "interrupted") {
        this.settleDenied(ask, INTERRUPTED_ASK);
        LOGGER.info(context, "a withdrawn ask's turn ended by a user stop; the ask was cut by the interrupt");
        continue;
      }
      if (ask.kind === "question") {
        // THE ANSWERS ARE NOT RELAYED, so the question settles as answered
        // on claude.ai with none drawn here; its tool's own result carries
        // what was chosen.
        this.settleQuestion(ask, REMOTE_QUESTION);
      } else {
        this.settlePermission(ask, {
          case: "answeredRemotely",
          value: create(conversationv1.AgentPermissionAnsweredRemotelySchema, {}),
        });
      }
      LOGGER.info(context, "a withdrawn ask was answered on claude.ai: its turn went on");
    }
  }

  private entry(
    agentId: conversationv1.AgentId,
    upsertKey: string,
    toolUseId: string,
    discriminator: string,
    update: conversationv1.AgentUpdate["update"],
  ): PersistEntry {
    return updateEntry({
      agentId,
      upsertKey,
      // The gate has no vendor RECORD uuid: it fires before the vendor writes
      // anything about the call. The call's own tool_use_id is the stable
      // coordinate for these rows, and it is unique per call by construction.
      source: { vendorUuid: toolUseId, discriminator },
      keepalive: this.deps.keepalive(agentId),
      turn: this.deps.turn(agentId),
      update,
    });
  }
}

/** What one vendor message says of a withdrawn ask: how it ended, and the evidence. */
interface WithdrawalVerdict {
  readonly how: "remote" | "interrupted";
  readonly evidence: string;
}

/**
 * Read `message` for what it says of the withdrawn `ask` (the rule is the file
 * comment's), or absence when it says nothing of it.
 *
 * AN INTERRUPTED TURN SAYS NOTHING MORE BEFORE ITS STOP: no gated call runs,
 * no agent speaks again, and the result is a user stop. So each piece of
 * evidence that the turn went on is evidence that the ask was answered.
 */
function withdrawalVerdict(ask: Pending, message: SdkMessage, mainAgentId: string): WithdrawalVerdict | undefined {
  switch (message.type) {
    case "result":
      return isUserStop(message)
        ? { how: "interrupted", evidence: "its turn ended by a user stop" }
        : { how: "remote", evidence: "its turn ended other than by a user stop" };
    case "assistant": {
      // THE ASKING AGENT SPEAKS AGAIN: the main agent on the main thread, a
      // subagent on the thread its spawning call names.
      const thread = spawningCallOfMessage(message) ?? mainAgentId;
      return thread === ask.agentId.value ? { how: "remote", evidence: "the asking agent spoke again" } : undefined;
    }
    case "tool_progress":
      return message.tool_use_id === ask.toolUseId ? { how: "remote", evidence: "the gated call is running" } : undefined;
    case "user": {
      const content = message.message.content;
      if (typeof content === "string") return undefined;
      const ran = content.some(
        (block) => block.type === "tool_result" && block.tool_use_id === ask.toolUseId && block.is_error !== true,
      );
      return ran ? { how: "remote", evidence: "the gated call ran" } : undefined;
    }
    default:
      return undefined;
  }
}

/** The trigger facts the vendor stated, or absence when it stated none. */
function permissionTrigger(options: {
  blockedPath?: string;
  decisionReason?: string;
  matchedAskRule?: { source: string; toolName: string; ruleContent?: string };
}): conversationv1.AgentPermissionTrigger | undefined {
  const blockedPath =
    options.blockedPath === undefined
      ? undefined
      : create(conversationv1.AgentPermissionBlockedPathSchema, { path: options.blockedPath });
  const askRule =
    options.matchedAskRule === undefined
      ? undefined
      : create(conversationv1.AgentPermissionAskRuleSchema, {
          source: options.matchedAskRule.source,
          toolName: options.matchedAskRule.toolName,
          ...(options.matchedAskRule.ruleContent === undefined
            ? {}
            : { ruleContent: options.matchedAskRule.ruleContent }),
        });
  const note =
    options.decisionReason === undefined
      ? undefined
      : create(conversationv1.AgentPermissionTriggerNoteSchema, { text: options.decisionReason });
  if (blockedPath === undefined && askRule === undefined && note === undefined) return undefined;
  return create(conversationv1.AgentPermissionTriggerSchema, {
    ...(blockedPath === undefined ? {} : { blockedPath }),
    ...(askRule === undefined ? {} : { askRule }),
    ...(note === undefined ? {} : { note }),
  });
}
