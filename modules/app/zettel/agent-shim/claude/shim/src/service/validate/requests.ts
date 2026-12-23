/**
 * service/validate/requests.ts — ONE base validate function per shim.v1 request
 * message.
 *
 * Each is called by its handler BEFORE the engine is touched, so an illegal
 * request never reaches the session. Every one delegates its message-typed
 * fields and oneof arms to `fields.ts`; nothing is validated twice and nothing
 * is validated nowhere.
 *
 * The workflow trio has no validator on purpose: `routes.ts` answers those
 * three `Unimplemented` before reading their requests, and validating a request
 * for a verb that does not exist would only pretend it does.
 */
import type { shimv1 } from "../../proto.js";
import { bindLog } from "../../log.js";
import { invalidArgument } from "../failures.js";
import {
  unsetField,
  validateAgentActivityId,
  validateAgentId,
  validateAgentInput,
  validateAgentModel,
  validateAgentEffortLevel,
  validateAutoCompaction,
  validateAgentPermissionMode,
  validateDetachedWorkId,
  emptyIdentity,
  validateForkPoint,
  validateHistoryPointer,
  validatePromptOrigin,
  validateSessionColdRemediation,
  validateSummarizer,
  validateStartTurnSentBy,
  validateTurnId,
  validateUserSaid,
  unsetOneof,
} from "./fields.js";

const LOGGER = bindLog("shim.service.validate.requests", { component: "shim-validate", operation: "shim.service.validate" });

/** Record a refusal once, at the boundary that made it, then rethrow. */
function refuse(rpc: string, err: unknown): never {
  LOGGER.debug(
    { cause: err },
    "refused a {rpc} request that violates the validation invariant", { rpc },
  );
  throw err;
}

/**
 * A `shim.v1.SessionProfile` at FIELD: THE PROFILE IS NEVER GUESSED, so an
 * unset one is refused rather than read as an agent session. The one check
 * every request carrying a profile makes.
 */
export function validateSessionProfile(profile: shimv1.SessionProfile | undefined, field: string): void {
  switch (profile?.kind.case) {
    case "agent":
      // THE STANDING IS NEVER GUESSED either: the system prompt's last
      // section states it, and an agent told the wrong one acts wrongly.
      if (profile.kind.value.standing?.kind.case === undefined) {
        throw unsetOneof(`${field}.agent.standing`);
      }
      // NOR IS THE SPACE A LEAD LEADS: it picks the lead's prescription.
      if (profile.kind.value.standing.kind.case === "lead" && profile.kind.value.standing.kind.value.space.case === undefined) {
        throw unsetOneof(`${field}.agent.standing.lead.space`);
      }
      // NOR IS THE LANDING: it picks the rules the agent lands its work by.
      if (profile.kind.value.landing?.landing.case === undefined) {
        throw unsetOneof(`${field}.agent.landing`);
      }
      // A LEAD'S LANDING TAKES ITS PRESCRIPTION FROM THE SPACE ITS STANDING
      // LEADS, so beside a linked worktree's standing it names no rules at
      // all.
      if (profile.kind.value.landing.landing.case === "lead" && profile.kind.value.standing.kind.case === "linkedWorkspace") {
        throw invalidArgument(
          `${field}.agent.landing is lead beside a linked_workspace standing; a lead's landing stands beside a standing that leads a space`,
        );
      }
      // AN AUTO-COMPACTION, when stated, names its setting: unset is on.
      if (profile.kind.value.autoCompaction !== undefined) {
        validateAutoCompaction(profile.kind.value.autoCompaction, `${field}.agent.auto_compaction`);
      }
      // NOR ARE THE TOOLS: an agent offered a tool whose feature is off
      // calls it, and one denied a tool it needs cannot.
      if (profile.kind.value.tools === undefined) {
        throw unsetField(`${field}.agent.tools`);
      }
      return;
    case "chat":
      if ((profile.kind.value.systemPrompt?.text ?? "").trim() === "") {
        throw unsetOneof(`${field}.chat.system_prompt`);
      }
      return;
    default:
      throw unsetOneof(field);
  }
}

/**
 * `shim.v1.SummarizeConversationRequest` — the workspace and profile every
 * query states, a whole summarizer, and exactly one use naming its
 * conversation.
 */
export function validateSummarizeConversationRequest(request: shimv1.SummarizeConversationRequest): void {
  try {
    if (request.workspaceName === "") {
      throw invalidArgument("summarize_conversation.workspace_name is empty; the summarizer's system prompt names the workspace");
    }
    validateSessionProfile(request.profile, "summarize_conversation.profile");
    validateSummarizer(request.summarizer, "summarize_conversation.summarizer");
    switch (request.use.case) {
      case "compact": {
        const compact = request.use.value;
        if (compact.vendorSessionId === "") throw emptyIdentity("summarize_conversation.compact.vendor_session_id");
        compact.rolledBackTurns.forEach((turn, index) => {
          validateTurnId(turn, `summarize_conversation.compact.rolled_back_turns[${index}]`);
        });
        return;
      }
      case "carry":
        if (request.use.value.vendorSessionId === "") throw emptyIdentity("summarize_conversation.carry.vendor_session_id");
        return;
      default:
        throw unsetOneof("summarize_conversation.use");
    }
  } catch (err) {
    refuse("SummarizeConversation", err);
  }
}

/** `shim.v1.StartSessionRequest` — fresh or resume, never neither. */
export function validateStartSessionRequest(request: shimv1.StartSessionRequest): void {
  try {
    // THE SYSTEM PROMPT NAMES THE WORKSPACE, so a start that names none is a
    // daemon that forgot to say, never a workspace with no name.
    if (request.workspaceName === "") {
      throw invalidArgument("start_session.workspace_name is empty; the system prompt names the workspace the session runs in");
    }
    validateSessionProfile(request.profile, "start_session.profile");
    switch (request.source.case) {
      case "fresh": {
        const fresh = request.source.value;
        // OPTIONAL SINCE LANDING 7: an UNSET model means "the SDK's own
        // default", and SessionStarted.effective_model states what took
        // effect. A model that IS named still has to be named properly — an
        // empty name is a caller that meant to say something and said nothing,
        // which is not the same request as saying nothing at all.
        if (fresh.model !== undefined) {
          validateAgentModel(fresh.model, "start_session.fresh.model");
        }
        validateAgentPermissionMode(fresh.permissionMode, "start_session.fresh.permission_mode");
        return;
      }
      case "resume": {
        const resume = request.source.value;
        if (resume.vendorSessionId === "") {
          throw unsetOneof("start_session.resume.vendor_session_id");
        }
        if (resume.coldRemediation !== undefined) {
          validateSessionColdRemediation(
            resume.coldRemediation,
            "start_session.resume.cold_remediation",
          );
        }
        // UNSET is a daemon that predates the field (the unstated mode, `auto`).
        if (resume.permissionMode !== undefined) {
          validateAgentPermissionMode(resume.permissionMode, "start_session.resume.permission_mode");
        }
        resume.rolledBackTurns.forEach((turn, index) => {
          validateTurnId(turn, `start_session.resume.rolled_back_turns[${index}]`);
        });
        return;
      }
      case "attach": {
        if ((request.source.value.detached?.carryPath ?? "") === "") {
          throw invalidArgument("start_session.attach.detached names no carry; only DetachSession's own answer can be attached to");
        }
        return;
      }
      default:
        throw unsetOneof("start_session.source");
    }
  } catch (err) {
    refuse("StartSession", err);
  }
}

/**
 * `shim.v1.WatchSessionRequest` — empty by design.
 *
 * The function exists anyway: the mapping convention is one base function per
 * message, and an empty message that acquires a field later must acquire its
 * validation at a site that already exists rather than at a site someone has to
 * remember to create.
 */
export function validateWatchSessionRequest(_request: shimv1.WatchSessionRequest): void {
  // No fields. Nothing to refuse.
}

/** `shim.v1.SetSessionModelRequest` — the model, the cold threshold, the remedy. */
export function validateSetSessionModelRequest(request: shimv1.SetSessionModelRequest): void {
  try {
    validateAgentModel(request.model, "set_session_model.model");
    if (request.coldRemediation !== undefined) {
      validateSessionColdRemediation(
        request.coldRemediation,
        "set_session_model.cold_remediation",
      );
    }
  } catch (err) {
    refuse("SetSessionModel", err);
  }
}

/** `shim.v1.SetSessionPermissionModeRequest` — the mode, as a set oneof arm. */
export function validateSetSessionPermissionModeRequest(
  request: shimv1.SetSessionPermissionModeRequest,
): void {
  try {
    validateAgentPermissionMode(
      request.permissionMode,
      "set_session_permission_mode.permission_mode",
    );
  } catch (err) {
    refuse("SetSessionPermissionMode", err);
  }
}

/** `shim.v1.SetSessionEffortRequest` — the level, never UNSPECIFIED. */
export function validateSetSessionEffortRequest(request: shimv1.SetSessionEffortRequest): void {
  try {
    validateAgentEffortLevel(request.effort, "set_session_effort.effort");
  } catch (err) {
    refuse("SetSessionEffort", err);
  }
}

/** `shim.v1.SetSessionAutoCompactionRequest` — the setting, required, with its arm set. */
export function validateSetSessionAutoCompactionRequest(request: shimv1.SetSessionAutoCompactionRequest): void {
  try {
    validateAutoCompaction(request.autoCompaction, "set_session_auto_compaction.auto_compaction");
  } catch (err) {
    refuse("SetSessionAutoCompaction", err);
  }
}

/**
 * `shim.v1.SetSessionRemoteControlRequest` — ON names the session, as
 * claude.ai lists it; a stated reattach id is never empty.
 *
 * OFF IGNORES BOTH, as the contract says: the name and the reattach id only
 * describe a bridge being brought up, so neither is refused on an OFF.
 */
export function validateSetSessionRemoteControlRequest(request: shimv1.SetSessionRemoteControlRequest): void {
  try {
    if (!request.enabled) return;
    if (request.name === "") {
      throw invalidArgument(
        "set_session_remote_control.name is empty; claude.ai lists a bridged session by the workspace's name",
      );
    }
    if (request.reattachBridgeSessionId === "") {
      throw invalidArgument(
        "set_session_remote_control.reattach_bridge_session_id is set but empty; omit it to create a new bridge session",
      );
    }
  } catch (err) {
    refuse("SetSessionRemoteControl", err);
  }
}

/** `shim.v1.HibernateRequest` — empty by design; see validateWatchSessionRequest. */
export function validateHibernateRequest(_request: shimv1.HibernateRequest): void {
  // No fields. Nothing to refuse.
}

/** `shim.v1.RetryVendorErrorNowRequest` — empty by design; the call is the request. */
export function validateRetryVendorErrorNowRequest(_request: shimv1.RetryVendorErrorNowRequest): void {
  // No fields. Nothing to refuse.
}

/** `shim.v1.NetworkChangedRequest` — empty by design; the call is the request. */
export function validateNetworkChangedRequest(_request: shimv1.NetworkChangedRequest): void {
  // No fields. Nothing to refuse.
}

/**
 * `shim.v1.SendKeepaliveRequest` — unset targets the served session; a parked
 * target names its conversation and the profile it runs under.
 */
export function validateSendKeepaliveRequest(request: shimv1.SendKeepaliveRequest): void {
  const parked = request.parked;
  if (parked === undefined) return;
  try {
    if (parked.vendorSessionId === "") {
      throw invalidArgument("send_keepalive.parked.vendor_session_id is empty; a parked keep-alive names the conversation it keeps");
    }
    validateSessionProfile(parked.profile, "send_keepalive.parked.profile");
  } catch (err) {
    refuse("SendKeepalive", err);
  }
}

/** `shim.v1.KillSessionRequest` — `force` is a primitive with a legal false. */
export function validateKillSessionRequest(_request: shimv1.KillSessionRequest): void {
  // `force` is a bool: false is a legitimate value, not an absence.
}

/** `shim.v1.DetachSessionRequest` — the shape the successor reads, which the refusal compares. */
export function validateDetachSessionRequest(request: shimv1.DetachSessionRequest): void {
  try {
    if (request.successor === undefined || request.successor.value === "") {
      throw invalidArgument("detach_session.successor is unset; a session is let go only for a successor whose state shape is named");
    }
  } catch (err) {
    refuse("DetachSession", err);
  }
}

/** `shim.v1.DescribeCarryRequest` — empty by design. */
export function validateDescribeCarryRequest(_request: shimv1.DescribeCarryRequest): void {
  // No fields. Nothing to refuse.
}

/**
 * `shim.v1.StartTurnRequest` — the turn, what was said, why, and what the
 * opening page carries. No page size: a page is the store's page.
 */
export function validateStartTurnRequest(request: shimv1.StartTurnRequest): void {
  try {
    validateTurnId(request.turn, "start_turn.turn");
    validateUserSaid(request.said, "start_turn.said");
    validatePromptOrigin(request.origin, "start_turn.origin");
    validateStartTurnSentBy(request.sentBy, request.origin, "start_turn.sent_by");
    // THE OPENING IS OPTIONAL — unset is the repaint, and tail_only carries
    // nothing to check — but a known_through mark must be a real pointer.
    if (request.opening.case === "knownThrough") {
      validateHistoryPointer(request.opening.value, "start_turn.known_through");
    }
  } catch (err) {
    refuse("StartTurn", err);
  }
}

/**
 * `shim.v1.WatchAgentRequest` — an UNSET target is legal and means the
 * session's prompt thread, which the shim resolves.
 */
export function validateWatchAgentRequest(request: shimv1.WatchAgentRequest): void {
  try {
    if (request.target !== undefined) validateAgentId(request.target, "watch_agent.target");
    // As on StartTurn: only a known_through mark has anything to validate.
    if (request.opening.case === "knownThrough") {
      validateHistoryPointer(request.opening.value, "watch_agent.known_through");
    }
  } catch (err) {
    refuse("WatchAgent", err);
  }
}

/** `shim.v1.UpdateAgentRequest` — an unset target addresses the main agent. */
export function validateUpdateAgentRequest(request: shimv1.UpdateAgentRequest): void {
  try {
    if (request.target !== undefined) validateAgentId(request.target, "update_agent.target");
    validateAgentInput(request.input, "update_agent.input");
  } catch (err) {
    refuse("UpdateAgent", err);
  }
}

/** `shim.v1.KillTurnRequest` — which turn, and whether to force. */
export function validateKillTurnRequest(request: shimv1.KillTurnRequest): void {
  try {
    validateTurnId(request.turn, "kill_turn.turn");
  } catch (err) {
    refuse("KillTurn", err);
  }
}

/**
 * `shim.v1.RollBackSessionRequest` — the turn cut before, every dropped turn
 * (`to_before` among them), and keep-or-restore, never neither.
 */
export function validateRollBackSessionRequest(request: shimv1.RollBackSessionRequest): void {
  try {
    validateTurnId(request.toBefore, "roll_back_session.to_before");
    request.droppedTurns.forEach((turn, index) => {
      validateTurnId(turn, `roll_back_session.dropped_turns[${index}]`);
    });
    if (request.droppedTurns[0]?.value !== request.toBefore?.value) {
      throw invalidArgument(
        "roll_back_session.dropped_turns must begin with to_before: the turns are drawn from it onward, oldest first",
      );
    }
    if (request.files.case === undefined) throw unsetOneof("roll_back_session.files");
  } catch (err) {
    refuse("RollBackSession", err);
  }
}

/** `shim.v1.WatchBashRequest` — which backgrounded shell. */
export function validateWatchBashRequest(request: shimv1.WatchBashRequest): void {
  try {
    validateDetachedWorkId(request.work, "watch_bash.work");
  } catch (err) {
    refuse("WatchBash", err);
  }
}

/** `shim.v1.StopBashRequest` — which backgrounded shell. */
export function validateStopBashRequest(request: shimv1.StopBashRequest): void {
  try {
    validateDetachedWorkId(request.work, "stop_bash.work");
  } catch (err) {
    refuse("StopBash", err);
  }
}

/** `shim.v1.DetachForegroundRequest` — which in-flight unit leaves the turn. */
export function validateDetachForegroundRequest(request: shimv1.DetachForegroundRequest): void {
  try {
    validateAgentActivityId(request.unit, "detach_foreground.unit");
  } catch (err) {
    refuse("DetachForeground", err);
  }
}

/**
 * `shim.v1.ReadTranscriptsRequest` — the request carries no fields (the shim
 * resolves the directory from its own identity), so there is nothing to
 * reject. The validator exists so `routes.ts` treats this verb exactly like
 * every other: validate, then delegate.
 */
export function validateReadTranscriptsRequest(_request: shimv1.ReadTranscriptsRequest): void {
  // Intentionally empty: an empty message has no illegal shape.
}

/** `shim.v1.ResolvePeerDeliveryRequest` — one delivery id, never empty. */
export function validateResolvePeerDeliveryRequest(request: shimv1.ResolvePeerDeliveryRequest): void {
  try {
    if ((request.deliveryId?.value ?? "") === "") {
      throw invalidArgument("resolve_peer_delivery.delivery_id is unset or empty; a delivery id is never the empty string");
    }
  } catch (err) {
    refuse("ResolvePeerDelivery", err);
  }
}

/** `shim.v1.ResolveVendorTaskRequest` — a session, and one task id, neither empty. */
export function validateResolveVendorTaskRequest(request: shimv1.ResolveVendorTaskRequest): void {
  try {
    if (request.session === undefined) {
      throw invalidArgument("resolve_vendor_task.session is unset; the store answers within one session's lineage");
    }
    validateAgentId(request.session, "resolve_vendor_task.session");
    if (request.vendorTaskId === "") {
      throw invalidArgument("resolve_vendor_task.vendor_task_id is empty; a task id is never the empty string");
    }
  } catch (err) {
    refuse("ResolveVendorTask", err);
  }
}

/**
 * `shim.v1.GetForkPointRequest` — the request carries no fields (the shim
 * answers for its own session), so there is nothing to reject.
 */
export function validateGetForkPointRequest(_request: shimv1.GetForkPointRequest): void {
  // Intentionally empty: an empty message has no illegal shape.
}

/** `shim.v1.ForkSessionRequest` — a parent, where it lives, and a point. */
export function validateForkSessionRequest(request: shimv1.ForkSessionRequest): void {
  try {
    if (request.parentVendorSessionId === "") {
      throw invalidArgument("fork_session.parent_vendor_session_id is empty; an identity is never the empty string");
    }
    if (request.parentWorkspaceDir === "") {
      throw invalidArgument("fork_session.parent_workspace_dir is empty; the parent's transcript is filed under a directory");
    }
    if (request.parentAccountRoot === "") {
      throw invalidArgument("fork_session.parent_account_root is empty; the parent's transcript is filed under an account root");
    }
    validateForkPoint(request.point, "fork_session.point");
  } catch (err) {
    refuse("ForkSession", err);
  }
}

/** `shim.v1.ReviseResponseRequest` — the response revised, and the instruction the side query is given. */
export function validateReviseResponseRequest(request: shimv1.ReviseResponseRequest): void {
  try {
    validateAgentActivityId(request.response, "revise_response.response");
    validateUserSaid(request.instruction, "revise_response.instruction");
  } catch (err) {
    refuse("ReviseResponse", err);
  }
}
