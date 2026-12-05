/**
 * What kind of session the shim drives (shim.v1 SessionProfile), as the engine
 * and the query factories carry it.
 *
 * THE DAEMON ALWAYS NAMES IT. An agent session is the workspace agent with the
 * user's settings, the coding tools and the agent metaprompt; a chat session
 * answers questions in a zettel thread with no filesystem settings, no tools,
 * and the daemon's own system prompt verbatim.
 */
import type { shimv1 } from "../proto.js";

/**
 * How the agent's workspace stands within its repository
 * (shim.v1.SessionProfileAgentStanding), which the system prompt states last
 * (metaprompt.ts, standingSection).
 */
export type WorkspaceStanding = "main_workspace" | "linked_workspace";

/**
 * How the agent's workspace lands its changes (shim.v1.SessionProfileAgentLanding):
 * through its repository's merge queue, or straight on the main branch while
 * it holds the queue bypass mode. It picks the system prompt's landing section
 * (metaprompt.ts) and whether the merge-queue skill is switched off
 * (sdk/real-query.ts).
 */
export type WorkspaceLanding = "through_queue" | "bypassing_queue" | "deploy_mediator" | "production_mediator";

/** The skill a bypassing session never loads: its rules are the ones bypassed. */
export const MERGE_QUEUE_SKILL = "agent-repl-merge-queue";

/** An agent working in a workspace. */
export interface AgentProfile {
  readonly kind: "agent";
  /** Whether the workspace is its repository's main workspace. */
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
    case "agent":
      return {
        kind: "agent",
        standing: standingFromProto(profile.kind.value.standing),
        landing: landingFromProto(profile.kind.value.landing),
        tools: toolsFromProto(profile.kind.value.tools),
      };
    case "chat":
      return { kind: "chat", systemPrompt: profile.kind.value.systemPrompt?.text ?? "" };
    default:
      throw new Error("shim session: StartSession reached the engine with no session profile");
  }
}

/**
 * Translate a validated agent profile's standing. An unset standing here is an
 * invariant violation: validateStartSessionRequest refuses it first.
 */
function standingFromProto(standing: shimv1.SessionProfileAgentStanding | undefined): WorkspaceStanding {
  switch (standing?.kind.case) {
    case "mainWorkspace":
      return "main_workspace";
    case "linkedWorkspace":
      return "linked_workspace";
    default:
      throw new Error("shim session: StartSession reached the engine with an agent profile that names no workspace standing");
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
 * Translate a validated agent profile's landing. An unset landing here is an
 * invariant violation: validateStartSessionRequest refuses it first.
 */
function landingFromProto(landing: shimv1.SessionProfileAgentLanding | undefined): WorkspaceLanding {
  switch (landing?.landing.case) {
    case "throughQueue":
      return "through_queue";
    case "bypassingQueue":
      return "bypassing_queue";
    case "deployMediator":
      return "deploy_mediator";
    case "productionMediator":
      return "production_mediator";
    default:
      throw new Error("shim session: StartSession reached the engine with an agent profile that names no landing");
  }
}
