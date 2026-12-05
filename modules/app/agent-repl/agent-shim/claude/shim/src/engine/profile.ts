/**
 * What kind of session the shim drives (shim.v1 SessionProfile), as the engine
 * and the query factories carry it.
 *
 * THE DAEMON ALWAYS NAMES IT. An agent session is the workspace agent with the
 * user's settings, the coding tools and the agent metaprompt; a chat session
 * answers questions in a zettel thread with no filesystem settings, no tools,
 * and the daemon's own system prompt verbatim.
 */
import { create } from "@bufbuild/protobuf";
import { shimv1 } from "../proto.js";

/**
 * The kind of space a lead leads (shim.v1.SessionProfileAgentLead.space),
 * which picks its section of the lead prescription (metaprompt.ts).
 */
export type LeadSpace = "repository" | "merge_queue" | "subsection" | "one_shots";

/**
 * How the agent's workspace stands within its repository
 * (shim.v1.SessionProfileAgentStanding), which the system prompt states last
 * (metaprompt.ts, standingSection): the lead of a space, or a linked worktree.
 * A daemon before the leads names its main workspace `main_workspace`, which
 * is read as the repository's lead.
 */
export type WorkspaceStanding =
  | { readonly kind: "lead"; readonly space: LeadSpace }
  | { readonly kind: "linked_workspace" };

/**
 * How the agent's workspace lands its changes (shim.v1.SessionProfileAgentLanding):
 * through its repository's merge queue, straight on the main branch while it
 * holds the queue bypass mode, or not at all, as a lead whose work lands
 * through the workspaces it creates. It picks the system prompt's landing
 * section (metaprompt.ts) and whether the merge-queue skill is switched off
 * (sdk/real-query.ts). A lead's landing always stands beside a lead standing,
 * which names the space whose prescription it takes.
 */
export type WorkspaceLanding = "through_queue" | "bypassing_queue" | "lead";

/**
 * Whether the vendor compacts a full context on its own
 * (shim.v1.SessionProfileAgentAutoCompaction). `on` is the vendor's default.
 */
export type AutoCompaction = "on" | "off";

/** The skill a bypassing session never loads: its rules are the ones bypassed. */
export const MERGE_QUEUE_SKILL = "agent-repl-merge-queue";

/** An agent working in a workspace. */
export interface AgentProfile {
  readonly kind: "agent";
  /** Whether the workspace leads a space, and which kind, or is a linked worktree. */
  readonly standing: WorkspaceStanding;
  /** How the workspace lands its changes. */
  readonly landing: WorkspaceLanding;
  /** agent-repl's own tools the session offers its agent. */
  readonly tools: AgentReplTools;
}

/**
 * agent-repl's own tools an agent session offers, as the daemon states them
 * (`shim.v1.SessionProfileAgent.tools`): each true only while the daemon
 * serves what the tool needs.
 */
export interface AgentReplTools {
  /** Whether `show_chess_board` is offered: only while the Chess.com features are on. */
  readonly chessBoard: boolean;
}

/** A chat answering questions under the daemon's system prompt. */
export interface ChatProfile {
  readonly kind: "chat";
  /** The whole system prompt, verbatim. Never blank. */
  readonly systemPrompt: string;
}

export type SessionProfile = AgentProfile | ChatProfile;

/**
 * Translate a validated request's profile. An unset profile or arm here is an
 * invariant violation: validateStartSessionRequest refuses both before the
 * engine ever sees the request.
 */
export function profileFromProto(profile: shimv1.SessionProfile | undefined): SessionProfile {
  switch (profile?.kind.case) {
    case "agent": {
      const { standing, landing } = standingAndLandingFromProto(profile.kind.value.standing, profile.kind.value.landing);
      return { kind: "agent", standing, landing, tools: toolsFromProto(profile.kind.value.tools) };
    }
    case "chat":
      return { kind: "chat", systemPrompt: profile.kind.value.systemPrompt?.text ?? "" };
    default:
      throw new Error("shim session: StartSession reached the engine with no session profile");
  }
}

/**
 * Translate a validated agent profile's standing and landing together, since
 * a landing from a daemon before the leads decides the standing too.
 *
 * COMPATIBILITY WITH A DAEMON ONE BUILD OLDER, which never sends the leads'
 * arms: its `main_workspace` standing is the repository's lead; its
 * `deploy_mediator` landing is the merge queue's lead and its
 * `production_mediator` landing the repository's lead, whatever standing it
 * sent beside them, since each names the space whose prescription it takes.
 *
 * A `lead` landing beside a standing that names no space is an invariant
 * violation: validateStartSessionRequest refuses it first.
 */
function standingAndLandingFromProto(
  standingWire: shimv1.SessionProfileAgentStanding | undefined,
  landingWire: shimv1.SessionProfileAgentLanding | undefined,
): { standing: WorkspaceStanding; landing: WorkspaceLanding } {
  const standing = standingFromProto(standingWire);
  switch (landingWire?.landing.case) {
    case "throughQueue":
      return { standing, landing: "through_queue" };
    case "bypassingQueue":
      return { standing, landing: "bypassing_queue" };
    case "lead":
      if (standing.kind !== "lead") {
        throw new Error("shim session: StartSession reached the engine with a lead's landing beside a standing that leads no space");
      }
      return { standing, landing: "lead" };
    case "deployMediator":
      return { standing: { kind: "lead", space: "merge_queue" }, landing: "lead" };
    case "productionMediator":
      return { standing: { kind: "lead", space: "repository" }, landing: "lead" };
    default:
      throw new Error("shim session: StartSession reached the engine with an agent profile that names no landing");
  }
}

/**
 * Translate a validated agent profile's standing. An unset standing, or a lead
 * naming no space, here is an invariant violation: validateStartSessionRequest
 * refuses both first.
 */
function standingFromProto(standing: shimv1.SessionProfileAgentStanding | undefined): WorkspaceStanding {
  switch (standing?.kind.case) {
    case "lead":
      return { kind: "lead", space: leadSpaceFromProto(standing.kind.value) };
    case "mainWorkspace":
      return { kind: "lead", space: "repository" };
    case "linkedWorkspace":
      return { kind: "linked_workspace" };
    default:
      throw new Error("shim session: StartSession reached the engine with an agent profile that names no workspace standing");
  }
}

/** Translate a validated lead's space. */
function leadSpaceFromProto(lead: shimv1.SessionProfileAgentLead): LeadSpace {
  switch (lead.space.case) {
    case "repository":
      return "repository";
    case "mergeQueue":
      return "merge_queue";
    case "subsection":
      return "subsection";
    case "oneShots":
      return "one_shots";
    default:
      throw new Error("shim session: StartSession reached the engine with a lead standing that names no space");
  }
}

/**
 * Translate a validated agent profile's tools. Unset tools here are an
 * invariant violation: validateStartSessionRequest refuses them first.
 */
function toolsFromProto(tools: shimv1.SessionProfileAgentTools | undefined): AgentReplTools {
  if (tools === undefined) {
    throw new Error("shim session: StartSession reached the engine with an agent profile that names no tools");
  }
  return { chessBoard: tools.chessBoard !== undefined };
}

/**
 * The auto-compaction a session starts with: its agent profile's
 * (`shim.v1.SessionProfileAgent.auto_compaction`), where UNSET MEANS ON, the
 * vendor's default, so a profile from a daemon before the setting is never
 * refused. A chat profile carries none and compacts as the vendor does.
 */
export function startingAutoCompaction(profile: shimv1.SessionProfile | undefined): AutoCompaction {
  if (profile?.kind.case !== "agent") return "on";
  const setting = profile.kind.value.autoCompaction;
  return setting === undefined ? "on" : autoCompactionFromProto(setting);
}

/**
 * Translate a validated auto-compaction setting. An unset arm here is an
 * invariant violation: the request validators refuse it first.
 */
export function autoCompactionFromProto(setting: shimv1.SessionProfileAgentAutoCompaction): AutoCompaction {
  switch (setting.setting.case) {
    case "on":
      return "on";
    case "off":
      return "off";
    default:
      throw new Error("shim session: an auto-compaction setting reached the engine with no arm set");
  }
}

/** The wire form of an auto-compaction setting, as an answer echoes it. */
export function autoCompactionToProto(setting: AutoCompaction): shimv1.SessionProfileAgentAutoCompaction {
  return create(shimv1.SessionProfileAgentAutoCompactionSchema, {
    setting:
      setting === "on"
        ? { case: "on", value: create(shimv1.SessionProfileAgentAutoCompactionOnSchema, {}) }
        : { case: "off", value: create(shimv1.SessionProfileAgentAutoCompactionOffSchema, {}) },
  });
}
