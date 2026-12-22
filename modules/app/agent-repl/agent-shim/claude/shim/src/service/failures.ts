/**
 * service/failures.ts — THE one spelling of every shim.v1 refusal.
 *
 * # Why a module instead of inline `create(...)` calls
 *
 * Each shim.v1 failure message is `detail` (a human string, never switched on)
 * plus a `kind`/`cause` ONEOF naming the machine-readable reason. Built inline,
 * a refusal is four lines of `create()` at every site, and the sites drift:
 * one handler answers `noSession`, another leaves the oneof unset and the
 * daemon receives an illegal message. Every refusal is minted here, by one
 * function per failure message (the base function of the proto→code mapping),
 * so the arm is chosen from a closed union the compiler checks and the oneof
 * can never be left unset.
 *
 * # The three refusal channels, and which one a verb uses
 *
 *   - A TYPED FAILURE in the response's own `result` oneof: the normal answer
 *     for a unary verb whose refusal is a fact about the session (no session,
 *     turn already open, model not in the catalog). It is a SUCCESSFUL rpc
 *     carrying a refusal, because the caller asked a legitimate question and
 *     got a legitimate answer.
 *   - A CONNECT ERROR: for refusals a response message cannot carry —
 *     `InvalidArgument` for a malformed request (there is no legal response to
 *     an illegal request), `NotFound` for a refused STREAM open (a stream has
 *     no failure message to put it in, so it closes at the transport), and
 *     `Unimplemented` for the workflow trio.
 *   - A SESSION FAULT on WatchSession: not a refusal at all, but the shim
 *     reporting its own degradation to whoever is listening.
 */
import { create } from "@bufbuild/protobuf";
import { Code, ConnectError } from "@connectrpc/connect";
import { conversationv1, shimv1 } from "../proto.js";
import { mainAgentId } from "../convert/ids.js";
import type { ForkPointAnswer } from "../engine/fork-point.js";
import type { ForkSessionOutcome } from "../engine/fork-session.js";
import type { LockHolderHow } from "../locks.js";
import {
  TRANSCRIPT_QUIET_AFTER_MS,
  type TranscriptSummary,
  type TranscriptsRead,
} from "../engine/transcripts.js";

// ---------------------------------------------------------------------------
// StartSession
// ---------------------------------------------------------------------------

/**
 * Why a session could not be started.
 *
 * `cold` carries evidence because the daemon needs the context cost and the
 * reason to offer the user a remediation, so a bare "it was cold" is
 * unactionable. `lockHolderUnavailable` carries the binary and how it failed,
 * because "our own lock helper failed" is fixed by fixing THAT binary, and
 * the reader must not have to dig it out of prose.
 */
/**
 * Whether asking again can help a failed vendor start.
 *
 * THE SHIM IS THE SOURCE OF TRUTH FOR THIS, because only the shim saw what the
 * vendor said and did before it failed (`StartSessionVendorStartFailed`'s own
 * comment is normative). `retryable` is transient: silence past a bound, a
 * process or stream that ended before it was ready, an overloaded / server /
 * network answer. `rejected` will fail the same way every time: a credential
 * rejection, a missing model, a refused resume, a blocking hook.
 */
export type VendorStartRetry = "retryable" | "rejected";

/**
 * WHOSE failure a RETRYABLE vendor start was (`StartSessionVendorStartRetryable
 * .cause`): `network` when this machine could not reach the network at all,
 * `vendor` when the vendor was silent, ended early or answered with a
 * transient error. The daemon draws a network fault for the first and a vendor
 * fault for the second while it retries.
 */
export type VendorStartCause = "network" | "vendor";

type StartSessionCause =
  | { readonly kind: "cold"; readonly cold: conversationv1.SessionCold }
  | {
      readonly kind: "vendorStartFailed";
      readonly retry: VendorStartRetry;
      readonly cause: VendorStartCause;
      /** The API's refusal a REJECTED start was, when it was one. */
      readonly apiFailure?: conversationv1.ApiRequestFailed | undefined;
    }
  | { readonly kind: "unknownSession" }
  | { readonly kind: "alreadyStarted" }
  | { readonly kind: "attachFailed" }
  | { readonly kind: "conversationOwned" }
  | { readonly kind: "lockHolderUnavailable"; readonly binary: string; readonly how: LockHolderHow };

/** The base constructor for `shim.v1.StartSessionFailure`. */
export function startSessionFailure(
  cause: StartSessionCause,
  detail: string,
): shimv1.StartSessionFailure {
  return create(shimv1.StartSessionFailureSchema, {
    detail,
    cause:
      cause.kind === "cold"
        ? { case: "cold", value: cause.cold }
        : cause.kind === "vendorStartFailed"
          ? { case: "vendorStartFailed", value: vendorStartFailed(cause.retry, cause.cause, cause.apiFailure) }
          : cause.kind === "unknownSession"
            ? { case: "unknownSession", value: create(shimv1.StartSessionUnknownSessionSchema, {}) }
            : cause.kind === "alreadyStarted"
              ? { case: "alreadyStarted", value: create(shimv1.StartSessionAlreadyStartedSchema, {}) }
              : cause.kind === "attachFailed"
                ? { case: "attachFailed", value: create(shimv1.StartSessionAttachFailedSchema, {}) }
                : cause.kind === "lockHolderUnavailable"
                  ? {
                      case: "lockHolderUnavailable",
                      value: create(shimv1.StartSessionLockHolderUnavailableSchema, {
                        failure: lockHolderFailure(cause.binary, cause.how),
                      }),
                    }
                  : { case: "conversationOwned", value: create(shimv1.StartSessionConversationOwnedSchema, {}) },
  });
}

/**
 * The `vendor_start_failed` arm, with its retry label ALWAYS set (a frame with
 * neither arm is malformed and the daemon treats it as a rejection), and a
 * retryable one's cause ALWAYS set too. A rejection carries the API's refusal
 * when it was one (`StartSessionVendorStartRejected.api_failure`); a retryable
 * failure never does. A failed start and a failed summarizer
 * (`SummarizeConversationFailure.summarizer_failed`) are both stated by it.
 */
function vendorStartFailed(
  retry: VendorStartRetry,
  cause: VendorStartCause,
  apiFailure: conversationv1.ApiRequestFailed | undefined,
): shimv1.StartSessionVendorStartFailed {
  switch (retry) {
    case "retryable":
      return create(shimv1.StartSessionVendorStartFailedSchema, {
        retry: {
          case: "retryable",
          value: create(shimv1.StartSessionVendorStartRetryableSchema, {
            cause:
              cause === "network"
                ? { case: "network", value: create(shimv1.StartSessionVendorStartNetworkSchema, {}) }
                : { case: "vendor", value: create(shimv1.StartSessionVendorStartVendorSchema, {}) },
          }),
        },
      });
    case "rejected":
      return create(shimv1.StartSessionVendorStartFailedSchema, {
        retry: {
          case: "rejected",
          value: create(shimv1.StartSessionVendorStartRejectedSchema, apiFailure === undefined ? {} : { apiFailure }),
        },
      });
  }
}

/** The base constructor for `conversation.v1.LockHolderFailure`. */
export function lockHolderFailure(binary: string, how: LockHolderHow): conversationv1.LockHolderFailure {
  return create(conversationv1.LockHolderFailureSchema, { binary, how: lockHolderHowArm(how) });
}

/** The `how` arm for one failure. */
function lockHolderHowArm(how: LockHolderHow): conversationv1.LockHolderFailure["how"] {
  switch (how.kind) {
    case "spawnFailed":
      return { case: "spawnFailed", value: create(conversationv1.LockHolderSpawnFailedSchema, { osError: how.osError }) };
    case "exited":
      return { case: "exited", value: create(conversationv1.LockHolderExitedSchema, { code: how.code, stderr: how.stderr }) };
    case "signaled":
      return { case: "signaled", value: create(conversationv1.LockHolderSignaledSchema, { signal: how.signal, stderr: how.stderr }) };
    case "misanswered":
      return { case: "misanswered", value: create(conversationv1.LockHolderMisansweredSchema, { line: how.line }) };
    case "silent":
      return { case: "silent", value: create(conversationv1.LockHolderSilentSchema, { timeoutMs: how.timeoutMs }) };
  }
}

/** The refusal as the whole response the handler returns. */
export function startSessionRefused(
  cause: StartSessionCause,
  detail: string,
): shimv1.StartSessionResponse {
  return create(shimv1.StartSessionResponseSchema, {
    result: { case: "failure", value: startSessionFailure(cause, detail) },
  });
}

/** The accepted answer, carrying the session's opening facts. */
export function startSessionStarted(session: conversationv1.SessionStarted): shimv1.StartSessionResponse {
  return create(shimv1.StartSessionResponseSchema, {
    result: {
      case: "success",
      value: create(shimv1.StartSessionSuccessSchema, { session }),
    },
  });
}

// ---------------------------------------------------------------------------
// SummarizeConversation
// ---------------------------------------------------------------------------

/**
 * Why a summary could not be written. `summarizerFailed` is labeled exactly as
 * a vendor start's failure is, because the summarizer is a vendor query and
 * the daemon reads its retry label with the same rules.
 */
type SummarizeConversationCause =
  | {
      readonly kind: "summarizerFailed";
      readonly retry: VendorStartRetry;
      readonly cause: VendorStartCause;
      /** The API's refusal a REJECTED summarizer was, when it was one. */
      readonly apiFailure?: conversationv1.ApiRequestFailed | undefined;
    }
  | { readonly kind: "unknownSession" }
  | { readonly kind: "alreadyStarted" };

/** The refusal as the whole `shim.v1.SummarizeConversationResponse`. */
export function summarizeConversationRefused(
  cause: SummarizeConversationCause,
  detail: string,
): shimv1.SummarizeConversationResponse {
  return create(shimv1.SummarizeConversationResponseSchema, {
    result: {
      case: "failure",
      value: create(shimv1.SummarizeConversationFailureSchema, {
        detail,
        cause:
          cause.kind === "summarizerFailed"
            ? { case: "summarizerFailed", value: vendorStartFailed(cause.retry, cause.cause, cause.apiFailure) }
            : cause.kind === "unknownSession"
              ? { case: "unknownSession", value: create(shimv1.StartSessionUnknownSessionSchema, {}) }
              : { case: "alreadyStarted", value: create(shimv1.StartSessionAlreadyStartedSchema, {}) },
      }),
    },
  });
}

/** A `compact` answered: the conversation's transcript ends on the summary. */
export function summarizeConversationCompacted(
  tokensBefore: number,
  tokensAfter: number,
): shimv1.SummarizeConversationResponse {
  return create(shimv1.SummarizeConversationResponseSchema, {
    result: {
      case: "success",
      value: create(shimv1.SummarizeConversationSuccessSchema, {
        use: {
          case: "compacted",
          value: create(shimv1.SummarizeConversationCompactedSchema, {
            tokensBefore: BigInt(tokensBefore),
            tokensAfter: BigInt(tokensAfter),
          }),
        },
      }),
    },
  });
}

/** A `carry` answered with the summary TEXT. */
export function summarizeConversationCarried(text: string): shimv1.SummarizeConversationResponse {
  return create(shimv1.SummarizeConversationResponseSchema, {
    result: {
      case: "success",
      value: create(shimv1.SummarizeConversationSuccessSchema, {
        use: { case: "carried", value: create(shimv1.SummarizeConversationCarriedSchema, { text }) },
      }),
    },
  });
}

// ---------------------------------------------------------------------------
// SetSessionModel
// ---------------------------------------------------------------------------

/** Why the model could not be changed. */
type SetSessionModelCause =
  | { readonly kind: "cold"; readonly cold: conversationv1.SessionCold }
  | { readonly kind: "modelNotInCatalog" }
  | { readonly kind: "noSession" }
  | { readonly kind: "vendorRefused" };

/** The base constructor for `shim.v1.SetSessionModelFailure`. */
export function setSessionModelFailure(
  cause: SetSessionModelCause,
  detail: string,
): shimv1.SetSessionModelFailure {
  return create(shimv1.SetSessionModelFailureSchema, {
    detail,
    cause:
      cause.kind === "cold"
        ? { case: "cold", value: cause.cold }
        : cause.kind === "modelNotInCatalog"
          ? { case: "modelNotInCatalog", value: create(shimv1.SetSessionModelNotInCatalogSchema, {}) }
          : cause.kind === "noSession"
            ? { case: "noSession", value: create(shimv1.SetSessionModelNoSessionSchema, {}) }
            : { case: "vendorRefused", value: create(shimv1.SetSessionModelVendorRefusedSchema, {}) },
  });
}

/** The refusal as the whole response the handler returns. */
export function setSessionModelRefused(
  cause: SetSessionModelCause,
  detail: string,
): shimv1.SetSessionModelResponse {
  return create(shimv1.SetSessionModelResponseSchema, {
    result: { case: "failure", value: setSessionModelFailure(cause, detail) },
  });
}

// ---------------------------------------------------------------------------
// SetSessionPermissionMode
// ---------------------------------------------------------------------------

/** Why the permission mode could not be changed. */
type SetSessionPermissionModeKind =
  | { readonly kind: "noSession" }
  | { readonly kind: "vendorRefused" };

/** The base constructor for `shim.v1.SetSessionPermissionModeFailure`. */
export function setSessionPermissionModeFailure(
  cause: SetSessionPermissionModeKind,
  detail: string,
): shimv1.SetSessionPermissionModeFailure {
  return create(shimv1.SetSessionPermissionModeFailureSchema, {
    detail,
    kind:
      cause.kind === "noSession"
        ? { case: "noSession", value: create(shimv1.SetSessionPermissionModeNoSessionSchema, {}) }
        : { case: "vendorRefused", value: create(shimv1.SetSessionPermissionModeVendorRefusedSchema, {}) },
  });
}

/** The refusal as the whole response the handler returns. */
export function setSessionPermissionModeRefused(
  cause: SetSessionPermissionModeKind,
  detail: string,
): shimv1.SetSessionPermissionModeResponse {
  return create(shimv1.SetSessionPermissionModeResponseSchema, {
    result: { case: "failure", value: setSessionPermissionModeFailure(cause, detail) },
  });
}

// ---------------------------------------------------------------------------
// SetSessionEffort
// ---------------------------------------------------------------------------

/** Why the effort level could not be changed. */
type SetSessionEffortCause =
  | { readonly kind: "notSupported" }
  | { readonly kind: "noSession" }
  | { readonly kind: "vendorRefused" };

/** The base constructor for `shim.v1.SetSessionEffortFailure`. */
export function setSessionEffortFailure(
  cause: SetSessionEffortCause,
  detail: string,
): shimv1.SetSessionEffortFailure {
  return create(shimv1.SetSessionEffortFailureSchema, {
    detail,
    cause:
      cause.kind === "notSupported"
        ? { case: "notSupported", value: create(shimv1.SetSessionEffortNotSupportedSchema, {}) }
        : cause.kind === "noSession"
          ? { case: "noSession", value: create(shimv1.SetSessionEffortNoSessionSchema, {}) }
          : { case: "vendorRefused", value: create(shimv1.SetSessionEffortVendorRefusedSchema, {}) },
  });
}

/** The refusal as the whole response the handler returns. */
export function setSessionEffortRefused(
  cause: SetSessionEffortCause,
  detail: string,
): shimv1.SetSessionEffortResponse {
  return create(shimv1.SetSessionEffortResponseSchema, {
    result: { case: "failure", value: setSessionEffortFailure(cause, detail) },
  });
}

// ---------------------------------------------------------------------------
// SetSessionAutoCompaction
// ---------------------------------------------------------------------------

/** Why the auto-compaction setting could not be applied. */
type SetSessionAutoCompactionCause =
  | { readonly kind: "noSession" }
  | { readonly kind: "vendorRefused" };

/** The base constructor for `shim.v1.SetSessionAutoCompactionFailure`. */
export function setSessionAutoCompactionFailure(
  cause: SetSessionAutoCompactionCause,
  detail: string,
): shimv1.SetSessionAutoCompactionFailure {
  return create(shimv1.SetSessionAutoCompactionFailureSchema, {
    detail,
    cause:
      cause.kind === "noSession"
        ? { case: "noSession", value: create(shimv1.SetSessionAutoCompactionNoSessionSchema, {}) }
        : { case: "vendorRefused", value: create(shimv1.SetSessionAutoCompactionVendorRefusedSchema, {}) },
  });
}

/** The refusal as the whole response the handler returns. */
export function setSessionAutoCompactionRefused(
  cause: SetSessionAutoCompactionCause,
  detail: string,
): shimv1.SetSessionAutoCompactionResponse {
  return create(shimv1.SetSessionAutoCompactionResponseSchema, {
    result: { case: "failure", value: setSessionAutoCompactionFailure(cause, detail) },
  });
}

/** The success answer, echoing the setting now in effect. */
export function setSessionAutoCompactionSucceeded(
  autoCompaction: shimv1.SessionProfileAgentAutoCompaction,
): shimv1.SetSessionAutoCompactionResponse {
  return create(shimv1.SetSessionAutoCompactionResponseSchema, {
    result: { case: "success", value: create(shimv1.SetSessionAutoCompactionSuccessSchema, { autoCompaction }) },
  });
}

// ---------------------------------------------------------------------------
// SetSessionRemoteControl
// ---------------------------------------------------------------------------

/** Why the Remote Control bridge could not be put in the requested state. */
type SetSessionRemoteControlCause = { readonly kind: "noSession" } | { readonly kind: "vendorRefused" };

/** The base constructor for `shim.v1.SetSessionRemoteControlFailure`. */
export function setSessionRemoteControlFailure(
  cause: SetSessionRemoteControlCause,
  detail: string,
): shimv1.SetSessionRemoteControlFailure {
  return create(shimv1.SetSessionRemoteControlFailureSchema, {
    detail,
    cause:
      cause.kind === "noSession"
        ? { case: "noSession", value: create(shimv1.SetSessionRemoteControlNoSessionSchema, {}) }
        : { case: "vendorRefused", value: create(shimv1.SetSessionRemoteControlVendorRefusedSchema, {}) },
  });
}

/** The refusal as the whole response the handler returns. */
export function setSessionRemoteControlRefused(
  cause: SetSessionRemoteControlCause,
  detail: string,
): shimv1.SetSessionRemoteControlResponse {
  return create(shimv1.SetSessionRemoteControlResponseSchema, {
    result: { case: "failure", value: setSessionRemoteControlFailure(cause, detail) },
  });
}

/**
 * The bridge is in the requested state. ON states the bridge's claude.ai
 * session id; OFF states none, and a caller that passed one anyway is a defect.
 */
export function setSessionRemoteControlSucceeded(
  bridge: { readonly enabled: true; readonly bridgeSessionId: string } | { readonly enabled: false },
): shimv1.SetSessionRemoteControlResponse {
  return create(shimv1.SetSessionRemoteControlResponseSchema, {
    result: {
      case: "success",
      value: create(shimv1.SetSessionRemoteControlSuccessSchema, {
        enabled: bridge.enabled,
        bridgeSessionId: bridge.enabled ? bridge.bridgeSessionId : "",
      }),
    },
  });
}

// ---------------------------------------------------------------------------
// Hibernate
// ---------------------------------------------------------------------------

/**
 * Why the shim cannot be stood down now.
 *
 * `HibernateError` carries NO `detail` field — the arm is the whole answer.
 */
type HibernateErrorKind =
  | { readonly kind: "turnInFlight" }
  | { readonly kind: "noSession" }
  | { readonly kind: "live"; readonly live: conversationv1.SessionLive };

/** The base constructor for `shim.v1.HibernateError`. */
export function hibernateError(cause: HibernateErrorKind): shimv1.HibernateError {
  return create(shimv1.HibernateErrorSchema, {
    kind:
      cause.kind === "turnInFlight"
        ? { case: "turnInFlight", value: create(shimv1.HibernateTurnInFlightSchema, {}) }
        : cause.kind === "live"
          ? { case: "live", value: cause.live }
          : { case: "noSession", value: create(shimv1.HibernateNoSessionSchema, {}) },
  });
}

/** The refusal as the whole response the handler returns. */
export function hibernateRefused(cause: HibernateErrorKind): shimv1.HibernateResponse {
  return create(shimv1.HibernateResponseSchema, {
    result: { case: "error", value: hibernateError(cause) },
  });
}

/** Why SendKeepalive sent no keep-alive: the shim's judgment, answered as a success. */
export type SendKeepaliveSkipReason =
  | { readonly kind: "busy"; readonly detail: string }
  | { readonly kind: "detachedWorkLive"; readonly liveItems: number }
  | { readonly kind: "cacheLapsed"; readonly lapsedAtMs: number };

/** SendKeepalive's refusal: no session (or no vendor query) to carry a keep-alive. */
export function sendKeepaliveNoSession(): shimv1.SendKeepaliveResponse {
  return sendKeepaliveError({ case: "noSession", value: create(shimv1.SendKeepaliveNoSessionSchema, {}) });
}

/** SendKeepalive judged the keep-alive sendable, and its submission failed. */
export function sendKeepaliveSubmitFailed(detail: string): shimv1.SendKeepaliveResponse {
  return sendKeepaliveError({ case: "submitFailed", value: create(shimv1.SendKeepaliveSubmitFailedSchema, { detail }) });
}

function sendKeepaliveError(kind: shimv1.SendKeepaliveError["kind"]): shimv1.SendKeepaliveResponse {
  return create(shimv1.SendKeepaliveResponseSchema, {
    result: { case: "error", value: create(shimv1.SendKeepaliveErrorSchema, { kind }) },
  });
}

/** SendKeepalive submitted the keep-alive. */
export function sendKeepaliveSent(): shimv1.SendKeepaliveResponse {
  return sendKeepaliveSuccess({ case: "sent", value: create(shimv1.SendKeepaliveSentSchema, {}) });
}

/** SendKeepalive sent no keep-alive, for REASON. */
export function sendKeepaliveSkipped(reason: SendKeepaliveSkipReason): shimv1.SendKeepaliveResponse {
  return sendKeepaliveSuccess({
    case: "skipped",
    value: create(shimv1.SendKeepaliveSkippedSchema, { reason: skipReasonArm(reason) }),
  });
}

function skipReasonArm(reason: SendKeepaliveSkipReason): shimv1.SendKeepaliveSkipped["reason"] {
  switch (reason.kind) {
    case "busy":
      return {
        case: "mainAgentBusy",
        value: create(shimv1.SendKeepaliveSkippedMainAgentBusySchema, { detail: reason.detail }),
      };
    case "detachedWorkLive":
      return {
        case: "detachedWorkLive",
        value: create(shimv1.SendKeepaliveSkippedDetachedWorkLiveSchema, { liveItems: reason.liveItems }),
      };
    case "cacheLapsed":
      return {
        case: "cacheLapsed",
        value: create(shimv1.SendKeepaliveSkippedCacheLapsedSchema, { lapsedAtMs: BigInt(reason.lapsedAtMs) }),
      };
  }
}

function sendKeepaliveSuccess(outcome: shimv1.SendKeepaliveSuccess["outcome"]): shimv1.SendKeepaliveResponse {
  return create(shimv1.SendKeepaliveResponseSchema, {
    result: { case: "success", value: create(shimv1.SendKeepaliveSuccessSchema, { outcome }) },
  });
}

/** The ack the daemon waits for before standing the shim down. */
export function hibernateAcked(): shimv1.HibernateResponse {
  return create(shimv1.HibernateResponseSchema, {
    result: { case: "success", value: create(shimv1.HibernateSuccessSchema, {}) },
  });
}


// ---------------------------------------------------------------------------
// KillSession
// ---------------------------------------------------------------------------

/**
 * Why the session was not ended.
 *
 * `live` is the refusal an unforced kill answers with, and it NAMES what is
 * live so the daemon can tell the user what forcing would destroy.
 */
type KillSessionCause =
  | { readonly kind: "live"; readonly live: conversationv1.SessionLive }
  | { readonly kind: "noSession" }
  | { readonly kind: "queryRefusedToEnd" };

/** The base constructor for `shim.v1.KillSessionFailure`. */
export function killSessionFailure(
  cause: KillSessionCause,
  detail: string,
): shimv1.KillSessionFailure {
  return create(shimv1.KillSessionFailureSchema, {
    detail,
    cause:
      cause.kind === "live"
        ? { case: "live", value: cause.live }
        : cause.kind === "noSession"
          ? { case: "noSession", value: create(shimv1.KillSessionNoSessionSchema, {}) }
          : { case: "queryRefusedToEnd", value: create(shimv1.KillSessionQueryRefusedToEndSchema, {}) },
  });
}

/** The refusal as the whole response the handler returns. */
export function killSessionRefused(
  cause: KillSessionCause,
  detail: string,
): shimv1.KillSessionResponse {
  return create(shimv1.KillSessionResponseSchema, {
    result: { case: "failure", value: killSessionFailure(cause, detail) },
  });
}

// ---------------------------------------------------------------------------
// DetachSession and DescribeCarry
// ---------------------------------------------------------------------------

/** Why the session was not let go. OWN is the shape this build writes. */
type DetachSessionCause =
  | { readonly kind: "noSession" }
  | { readonly kind: "shapeDiffers"; readonly own: string | undefined }
  | { readonly kind: "busy" }
  | { readonly kind: "handoffFailed" };

/** A shape as the wire states it. */
function carryShapeOf(value: string): shimv1.CarryShape {
  return create(shimv1.CarryShapeSchema, { value });
}

/** The base constructor for `shim.v1.DetachSessionFailure`. */
export function detachSessionFailure(cause: DetachSessionCause, detail: string): shimv1.DetachSessionFailure {
  return create(shimv1.DetachSessionFailureSchema, { detail, cause: detachSessionCause(cause) });
}

function detachSessionCause(cause: DetachSessionCause): shimv1.DetachSessionFailure["cause"] {
  switch (cause.kind) {
    case "noSession":
      return { case: "noSession", value: create(shimv1.DetachSessionNoSessionSchema, {}) };
    case "shapeDiffers":
      return {
        case: "shapeDiffers",
        // A BUILD WITH NO SHAPE STATES NONE: only one run from its sources.
        value: create(shimv1.DetachSessionShapeDiffersSchema, cause.own === undefined ? {} : { own: carryShapeOf(cause.own) }),
      };
    case "busy":
      return { case: "busy", value: create(shimv1.DetachSessionBusySchema, {}) };
    case "handoffFailed":
      return { case: "handoffFailed", value: create(shimv1.DetachSessionHandoffFailedSchema, {}) };
  }
}

/** The refusal as the whole response the handler returns. */
export function detachSessionRefused(cause: DetachSessionCause, detail: string): shimv1.DetachSessionResponse {
  return create(shimv1.DetachSessionResponseSchema, {
    result: { case: "failure", value: detachSessionFailure(cause, detail) },
  });
}

/** The session was let go; the next shim attaches with what CARRY_PATH holds. */
export function detachSessionDetached(carryPath: string): shimv1.DetachSessionResponse {
  return create(shimv1.DetachSessionResponseSchema, {
    result: {
      case: "success",
      value: create(shimv1.DetachSessionSuccessSchema, { detached: create(shimv1.DetachedSessionSchema, { carryPath }) }),
    },
  });
}

/** The shape this build reads, or that it was never given one. */
export function carryDescribed(shape: string | undefined): shimv1.DescribeCarryResponse {
  return create(shimv1.DescribeCarryResponseSchema, {
    result:
      shape === undefined
        ? {
            case: "failure",
            value: create(shimv1.DescribeCarryFailureSchema, { detail: "this shim runs unbundled, so its build stated no carry shape" }),
          }
        : { case: "success", value: create(shimv1.DescribeCarrySuccessSchema, { shape: carryShapeOf(shape) }) },
  });
}

/** The session ended; `closed` says how, and names what died with it. */
export function killSessionClosed(
  closed: conversationv1.SessionKilled,
): shimv1.KillSessionResponse {
  return create(shimv1.KillSessionResponseSchema, {
    result: { case: "success", value: create(shimv1.KillSessionSuccessSchema, { closed }) },
  });
}

// ---------------------------------------------------------------------------
// StartTurn
// ---------------------------------------------------------------------------

/** Why a turn could not be started. */
type StartTurnKind =
  // Always the daemon's own double-submit: a StartTurn arriving during the
  // shim's keep-alive waits for it inside the shim and never lands here.
  | { readonly kind: "turnAlreadyOpen" }
  | { readonly kind: "noSession" }
  | { readonly kind: "vendorRefused" }
  | { readonly kind: "queryDead" }
  // A `join_running_turn` start while an ask blocks the vendor.
  | { readonly kind: "askOpen" }
  // The vendor's transcript already holds the turn's prompt, so it is never
  // pushed again (shim.v1.StartTurnFailure.prompt_recorded).
  | { readonly kind: "promptRecorded" }
  // A `join_running_turn` start with no turn open for it to join
  // (shim.v1.StartTurnFailure.no_turn_to_join).
  | { readonly kind: "noTurnToJoin" };

/** The base constructor for `shim.v1.StartTurnFailure`. */
export function startTurnFailure(cause: StartTurnKind, detail: string): shimv1.StartTurnFailure {
  return create(shimv1.StartTurnFailureSchema, {
    detail,
    kind:
      cause.kind === "turnAlreadyOpen"
        ? {
            case: "turnAlreadyOpen",
            value: create(shimv1.StartTurnTurnAlreadyOpenSchema, {}),
          }
        : cause.kind === "noSession"
          ? { case: "noSession", value: create(shimv1.StartTurnNoSessionSchema, {}) }
          : cause.kind === "vendorRefused"
            ? { case: "vendorRefused", value: create(shimv1.StartTurnVendorRefusedSchema, {}) }
            : cause.kind === "askOpen"
              ? { case: "askOpen", value: create(shimv1.StartTurnAskOpenSchema, {}) }
              : cause.kind === "promptRecorded"
                ? { case: "promptRecorded", value: create(shimv1.StartTurnPromptRecordedSchema, {}) }
                : cause.kind === "noTurnToJoin"
                  ? { case: "noTurnToJoin", value: create(shimv1.StartTurnNoTurnToJoinSchema, {}) }
                  : { case: "queryDead", value: create(shimv1.StartTurnQueryDeadSchema, {}) },
  });
}

/** The refusal as the whole response the handler returns. */
export function startTurnRefused(cause: StartTurnKind, detail: string): shimv1.StartTurnResponse {
  return create(shimv1.StartTurnResponseSchema, {
    result: { case: "failure", value: startTurnFailure(cause, detail) },
  });
}

/**
 * The prompt was delivered; the record that comes back IS the turn's prompt.
 *
 * ONE CALL SUBMITS AND PAINTS, so the opening page rides the answer. The page is
 * REQUIRED: an empty page is a page with no entries and a `floor`, never an
 * absent one — a consumer handed no page cannot tell "nothing to paint" from
 * "the shim forgot", and would draw a blank feed either way.
 */
export function startTurnAccepted(
  prompt: conversationv1.AgentPrompt,
  page: conversationv1.HistoryPage,
): shimv1.StartTurnResponse {
  return create(shimv1.StartTurnResponseSchema, {
    result: { case: "success", value: create(shimv1.StartTurnSuccessSchema, { prompt, page }) },
  });
}

/**
 * The page a StartTurn answers with when the record could not be read.
 *
 * A REFUSAL IS NOT AN OPTION HERE: the prompt is already durable and already
 * delivered by the time the page is read, so answering `failure` would tell the
 * daemon a turn did not start that is running. An empty page with a `floor` is
 * the honest shape — "there is nothing to paint from here" — and the caller's
 * own WatchAgent tail carries everything the turn produces.
 */
export function emptyOpeningPage(): conversationv1.HistoryPage {
  return create(conversationv1.HistoryPageSchema, {
    boundary: { case: "floor", value: create(conversationv1.HistoryFloorSchema, {}) },
  });
}

// ---------------------------------------------------------------------------
// UpdateAgent
// ---------------------------------------------------------------------------

/**
 * Why the agent did not accept what was said to it.
 *
 * `answerMismatch` is the permission gate's own refusal: an answer whose
 * echoed values do not match the pending callback the shim already holds is
 * rejected rather than guessed at.
 */
type UpdateAgentKind =
  | { readonly kind: "unknownAgent" }
  | { readonly kind: "noOpenAsk" }
  | { readonly kind: "answerMismatch" }
  | { readonly kind: "nothingRunning" }
  | { readonly kind: "noSession" }
  /**
   * The input is well-formed and the agent is known, but the VENDOR OFFERS NO
   * ROUTE to deliver it to this agent kind.
   *
   * NOT `nothingRunning`, which is a claim about the agent's STATE and would
   * send a caller looking for a live agent that was live all along. The same
   * input to the main agent would deliver; the gap is the SDK's.
   */
  | { readonly kind: "notDeliverable" }
  /**
   * A PROMPT reached a subagent whose OWN TURN IS ALREADY RUNNING.
   *
   * A fact about the agent's state, distinct from `notDeliverable`: the route
   * question never arises, because the addressee is busy. The daemon relays it
   * as `SubmitPromptError.bubble_refused{agent_busy}` — it is the one producer
   * of that relay (landing 7, 2026-09-02).
   */
  | { readonly kind: "agentBusy" };

/** The base constructor for `shim.v1.UpdateAgentFailure`. */
export function updateAgentFailure(
  cause: UpdateAgentKind,
  detail: string,
): shimv1.UpdateAgentFailure {
  return create(shimv1.UpdateAgentFailureSchema, {
    detail,
    kind:
      cause.kind === "agentBusy"
        ? { case: "agentBusy", value: create(shimv1.UpdateAgentAgentBusySchema, {}) }
        : cause.kind === "unknownAgent"
        ? { case: "unknownAgent", value: create(shimv1.UpdateAgentUnknownAgentSchema, {}) }
        : cause.kind === "noOpenAsk"
          ? { case: "noOpenAsk", value: create(shimv1.UpdateAgentNoOpenAskSchema, {}) }
          : cause.kind === "answerMismatch"
            ? { case: "answerMismatch", value: create(shimv1.UpdateAgentAnswerMismatchSchema, {}) }
            : cause.kind === "nothingRunning"
              ? { case: "nothingRunning", value: create(shimv1.UpdateAgentNothingRunningSchema, {}) }
              : cause.kind === "noSession"
                ? { case: "noSession", value: create(shimv1.UpdateAgentNoSessionSchema, {}) }
                : {
                    case: "notDeliverable",
                    value: create(shimv1.UpdateAgentNotDeliverableSchema, {}),
                  },
  });
}

/** The refusal as the whole response the handler returns. */
export function updateAgentRefused(
  cause: UpdateAgentKind,
  detail: string,
): shimv1.UpdateAgentResponse {
  return create(shimv1.UpdateAgentResponseSchema, {
    result: { case: "failure", value: updateAgentFailure(cause, detail) },
  });
}

/** Delivered. Everything it produces arrives on the agent's own stream. */
export function updateAgentDelivered(): shimv1.UpdateAgentResponse {
  return create(shimv1.UpdateAgentResponseSchema, {
    result: { case: "success", value: create(shimv1.UpdateAgentSuccessSchema, {}) },
  });
}

// ---------------------------------------------------------------------------
// KillTurn
// ---------------------------------------------------------------------------

/** Why the turn was not ended. `live` names the transitive refusal set. */
type KillTurnCause =
  | { readonly kind: "live"; readonly live: conversationv1.TurnLive }
  | { readonly kind: "notTheOpenTurn" }
  | { readonly kind: "noTurnOpen" }
  | { readonly kind: "noSession" };

/** The base constructor for `shim.v1.KillTurnFailure`. */
export function killTurnFailure(cause: KillTurnCause, detail: string): shimv1.KillTurnFailure {
  return create(shimv1.KillTurnFailureSchema, {
    detail,
    cause:
      cause.kind === "live"
        ? { case: "live", value: cause.live }
        : cause.kind === "notTheOpenTurn"
          ? { case: "notTheOpenTurn", value: create(shimv1.KillTurnNotTheOpenTurnSchema, {}) }
          : cause.kind === "noTurnOpen"
            ? { case: "noTurnOpen", value: create(shimv1.KillTurnNoTurnOpenSchema, {}) }
            : { case: "noSession", value: create(shimv1.KillTurnNoSessionSchema, {}) },
  });
}

/** The refusal as the whole response the handler returns. */
export function killTurnRefused(cause: KillTurnCause, detail: string): shimv1.KillTurnResponse {
  return create(shimv1.KillTurnResponseSchema, {
    result: { case: "failure", value: killTurnFailure(cause, detail) },
  });
}

/** The turn ended; `killed` says whether anything died with it. */
export function killTurnKilled(killed: conversationv1.TurnKilled): shimv1.KillTurnResponse {
  return create(shimv1.KillTurnResponseSchema, {
    result: { case: "success", value: create(shimv1.KillTurnSuccessSchema, { killed }) },
  });
}

// ---------------------------------------------------------------------------
// RollBackSession
// ---------------------------------------------------------------------------

/**
 * Why the conversation was not rolled back. The vendor's own words ride the
 * two arms that relay a vendor's no, verbatim.
 */
export type RollBackSessionCause =
  | { readonly kind: "noSession" }
  | { readonly kind: "promptNotRecorded" }
  | { readonly kind: "unseenPrompt"; readonly vendorPromptUuid: string }
  | { readonly kind: "filesNotRestorable"; readonly vendorMessage: string };

/** The base constructor for `shim.v1.RollBackSessionFailure`. */
export function rollBackSessionFailure(cause: RollBackSessionCause, detail: string): shimv1.RollBackSessionFailure {
  return create(shimv1.RollBackSessionFailureSchema, { detail, cause: rollBackSessionFailureArm(cause) });
}

/** The failure's `cause` oneof arm, chosen from the closed union. */
function rollBackSessionFailureArm(cause: RollBackSessionCause): shimv1.RollBackSessionFailure["cause"] {
  switch (cause.kind) {
    case "noSession":
      return { case: "noSession", value: create(shimv1.RollBackSessionNoSessionSchema, {}) };
    case "promptNotRecorded":
      return { case: "promptNotRecorded", value: create(shimv1.RollBackSessionPromptNotRecordedSchema, {}) };
    case "unseenPrompt":
      return {
        case: "unseenPrompt",
        value: create(shimv1.RollBackSessionUnseenPromptSchema, { vendorPromptUuid: cause.vendorPromptUuid }),
      };
    case "filesNotRestorable":
      return {
        case: "filesNotRestorable",
        value: create(shimv1.RollBackSessionFilesNotRestorableSchema, { vendorMessage: cause.vendorMessage }),
      };
  }
}

/** The refusal as the whole response the handler returns. */
export function rollBackSessionRefused(cause: RollBackSessionCause, detail: string): shimv1.RollBackSessionResponse {
  return create(shimv1.RollBackSessionResponseSchema, {
    result: { case: "failure", value: rollBackSessionFailure(cause, detail) },
  });
}

/**
 * The conversation now ends just before the prompt. `restoredPaths` is present
 * exactly when `restore_files` was asked: the files the restore changed back.
 */
export function rollBackSessionSucceeded(restoredPaths: readonly string[] | undefined): shimv1.RollBackSessionResponse {
  return create(shimv1.RollBackSessionResponseSchema, {
    result: {
      case: "success",
      value: create(shimv1.RollBackSessionSuccessSchema, {
        ...(restoredPaths === undefined
          ? {}
          : { filesRestored: create(shimv1.RollBackSessionFilesRestoredSchema, { paths: [...restoredPaths] }) }),
      }),
    },
  });
}

// ---------------------------------------------------------------------------
// StopBash
// ---------------------------------------------------------------------------

/** Why the backgrounded shell was not stopped. */
type StopBashKind = { readonly kind: "unknownWork" } | { readonly kind: "alreadyEnded" };

/** The base constructor for `shim.v1.StopBashFailure`. */
export function stopBashFailure(cause: StopBashKind, detail: string): shimv1.StopBashFailure {
  return create(shimv1.StopBashFailureSchema, {
    detail,
    kind:
      cause.kind === "unknownWork"
        ? { case: "unknownWork", value: create(shimv1.StopBashUnknownWorkSchema, {}) }
        : { case: "alreadyEnded", value: create(shimv1.StopBashAlreadyEndedSchema, {}) },
  });
}

/** The refusal as the whole response the handler returns. */
export function stopBashRefused(cause: StopBashKind, detail: string): shimv1.StopBashResponse {
  return create(shimv1.StopBashResponseSchema, {
    result: { case: "failure", value: stopBashFailure(cause, detail) },
  });
}

/** Stopped. The run's own terminal arrives on its WatchBash stream. */
export function stopBashStopped(): shimv1.StopBashResponse {
  return create(shimv1.StopBashResponseSchema, {
    result: { case: "success", value: create(shimv1.StopBashSuccessSchema, {}) },
  });
}

// ---------------------------------------------------------------------------
// DetachForeground
// ---------------------------------------------------------------------------

/** Why the in-flight unit could not be moved onto its own stream. */
type DetachForegroundKind =
  | { readonly kind: "unknownUnit" }
  | { readonly kind: "alreadyConcluded" }
  | { readonly kind: "notDetachable" }
  | { readonly kind: "noSession" }
  /**
   * The vendor matched no foreground task for this unit: it left the
   * foreground between the shim's check and the vendor's.
   *
   * NOT `notDetachable`, which says the unit's KIND cannot detach — a claim
   * that is false for a shell or a subagent and would tell a caller to stop
   * offering the affordance for work that detaches routinely.
   */
  | { readonly kind: "notInForeground" };

/** The base constructor for `shim.v1.DetachForegroundFailure`. */
export function detachForegroundFailure(
  cause: DetachForegroundKind,
  detail: string,
): shimv1.DetachForegroundFailure {
  return create(shimv1.DetachForegroundFailureSchema, {
    detail,
    kind:
      cause.kind === "unknownUnit"
        ? { case: "unknownUnit", value: create(shimv1.DetachForegroundUnknownUnitSchema, {}) }
        : cause.kind === "alreadyConcluded"
          ? { case: "alreadyConcluded", value: create(shimv1.DetachForegroundAlreadyConcludedSchema, {}) }
          : cause.kind === "notDetachable"
            ? { case: "notDetachable", value: create(shimv1.DetachForegroundNotDetachableSchema, {}) }
            : cause.kind === "noSession"
              ? { case: "noSession", value: create(shimv1.DetachForegroundNoSessionSchema, {}) }
              : {
                  case: "notInForeground",
                  value: create(shimv1.DetachForegroundNotInForegroundSchema, {}),
                },
  });
}

/** The refusal as the whole response the handler returns. */
export function detachForegroundRefused(
  cause: DetachForegroundKind,
  detail: string,
): shimv1.DetachForegroundResponse {
  return create(shimv1.DetachForegroundResponseSchema, {
    result: { case: "failure", value: detachForegroundFailure(cause, detail) },
  });
}

/** Detached. The turn now announces it and the consumer opens the Watch. */
export function detachForegroundDetached(): shimv1.DetachForegroundResponse {
  return create(shimv1.DetachForegroundResponseSchema, {
    result: { case: "success", value: create(shimv1.DetachForegroundSuccessSchema, {}) },
  });
}

// ---------------------------------------------------------------------------
// ReadTranscripts
// ---------------------------------------------------------------------------

/** One conversation as the wire states it, built from what its file stated. */
function transcriptMessage(summary: TranscriptSummary): shimv1.Transcript {
  const facts = summary.facts;
  return create(shimv1.TranscriptSchema, {
    vendorSessionId: summary.vendorSessionId,
    // EVERY OPTIONAL FIELD IS LEFT UNSET WHEN THE TRANSCRIPT STATES NOTHING.
    // A zero that cannot be told from an absence is how a chooser ends up
    // ranking an unreadable conversation as the smallest one.
    lastRequestAtMs: facts.lastRequestAtMs === 0 ? undefined : BigInt(facts.lastRequestAtMs),
    contextTokens: facts.sawUsage ? BigInt(facts.contextTokens) : undefined,
    lastModel:
      facts.lastModel === undefined
        ? undefined
        : create(conversationv1.AgentModelSchema, { name: facts.lastModel }),
    opening: facts.opening,
    prompts: facts.prompts,
    bound: summary.bound ? create(shimv1.TranscriptBoundSchema, {}) : undefined,
    cleared:
      facts.clearedAtMs === undefined
        ? undefined
        : create(shimv1.TranscriptClearedSchema, { atMs: BigInt(facts.clearedAtMs) }),
    active:
      summary.activeAtMs === undefined
        ? undefined
        : create(shimv1.TranscriptActiveSchema, {
            atMs: BigInt(summary.activeAtMs),
            quietAfterMs: BigInt(TRANSCRIPT_QUIET_AFTER_MS),
          }),
  });
}

/** The directory's conversations as the whole response the handler returns. */
export function transcriptsRead(
  transcripts: readonly TranscriptSummary[],
): shimv1.ReadTranscriptsResponse {
  return create(shimv1.ReadTranscriptsResponseSchema, {
    result: {
      case: "success",
      value: create(shimv1.ReadTranscriptsSuccessSchema, {
        transcripts: transcripts.map(transcriptMessage),
      }),
    },
  });
}

/** The refusal as the whole response the handler returns. */
export function transcriptsRefused(
  read: Extract<TranscriptsRead, { kind: "no_project_dir" | "unreadable" }>,
): shimv1.ReadTranscriptsResponse {
  return create(shimv1.ReadTranscriptsResponseSchema, {
    result: {
      case: "failure",
      value: create(shimv1.ReadTranscriptsFailureSchema, {
        cause:
          read.kind === "no_project_dir"
            ? {
                case: "noProjectDir",
                value: create(shimv1.ReadTranscriptsNoProjectDirSchema, {
                  searchedPath: read.searchedPath,
                }),
              }
            : {
                case: "unreadable",
                value: create(shimv1.ReadTranscriptsUnreadableSchema, {
                  searchedPath: read.searchedPath,
                  detail: read.detail,
                }),
              },
      }),
    },
  });
}

// ---------------------------------------------------------------------------
// SessionFault — the shim reporting its OWN degradation
// ---------------------------------------------------------------------------

/**
 * What broke inside the shim.
 *
 * NOT a refusal of anything: a fault rides WatchSession as a diagnostics
 * change, so the daemon learns the shim is degraded even when no rpc failed.
 */
type SessionFaultKind =
  | { readonly kind: "storeUnreachable" }
  | { readonly kind: "converterDefect" }
  | { readonly kind: "logSinkPoisoned" }
  | { readonly kind: "keepaliveFailed" }
  | { readonly kind: "vendorQueryFailed" }
  | { readonly kind: "networkUnreachable" };

/** The base constructor for `conversation.v1.SessionFault`. */
export function sessionFault(
  cause: SessionFaultKind,
  component: string,
  detail: string,
): conversationv1.SessionFault {
  return create(conversationv1.SessionFaultSchema, {
    component,
    detail,
    kind:
      cause.kind === "storeUnreachable"
        ? { case: "storeUnreachable", value: create(conversationv1.SessionFaultStoreUnreachableSchema, {}) }
        : cause.kind === "converterDefect"
          ? { case: "converterDefect", value: create(conversationv1.SessionFaultConverterDefectSchema, {}) }
          : cause.kind === "logSinkPoisoned"
            ? { case: "logSinkPoisoned", value: create(conversationv1.SessionFaultLogSinkPoisonedSchema, {}) }
            : cause.kind === "keepaliveFailed"
              ? { case: "keepaliveFailed", value: create(conversationv1.SessionFaultKeepaliveFailedSchema, {}) }
              : cause.kind === "vendorQueryFailed"
                ? { case: "vendorQueryFailed", value: create(conversationv1.SessionFaultVendorQueryFailedSchema, {}) }
                : { case: "networkUnreachable", value: create(conversationv1.SessionFaultNetworkUnreachableSchema, {}) },
  });
}

// ---------------------------------------------------------------------------
// Transport-level refusals
// ---------------------------------------------------------------------------

/**
 * A request the shim cannot answer because it is not a legal request.
 *
 * There is deliberately no typed failure for this: a response message would
 * have to be built from a request the shim could not read, and answering
 * "success: false" to a malformed request teaches the caller that its message
 * was understood.
 */
export function invalidArgument(detail: string): ConnectError {
  return new ConnectError(detail, Code.InvalidArgument);
}

/**
 * A refused STREAM open: an unknown watch target, a work id nobody knows, a
 * store token the store has forgotten.
 *
 * A stream has no failure message to carry a refusal — its response type is
 * the frame it streams — so the refusal closes the stream at the transport.
 */
export function notFound(detail: string): ConnectError {
  return new ConnectError(detail, Code.NotFound);
}

/**
 * A stream the STORE could not serve: its socket stayed down through the read
 * half's whole retry schedule. Not a refusal (the handle may exist), so never
 * `not_found`: the caller re-opens once the store is back.
 */
export function storeUnavailable(detail: string): ConnectError {
  return new ConnectError(detail, Code.Unavailable);
}

/**
 * WORKFLOW IS KICKED (ruled 2026-08-29). The three workflow verbs stay in the
 * contract and answer this until the wave that implements them.
 *
 * `Unimplemented` and not an empty success: a caller that receives an empty
 * workflow cannot tell "no workflows" from "this shim does not do workflows",
 * and would render the difference as an absence rather than as a gap.
 */
export function unimplemented(rpc: string): ConnectError {
  return new ConnectError(
    `shim.v1.${rpc} is not implemented in this wave (workflow is kicked); the verb exists in the contract and answers Unimplemented until it is`,
    Code.Unimplemented,
  );
}

/**
 * An exception no handler anticipated.
 *
 * A `ConnectError` is a refusal the shim MEANT to make and passes through
 * unchanged; anything else is a defect, and answering a bare `internal error`
 * with no detail loses the one piece of evidence the caller could act on. So
 * the detail names the rpc and carries the exception's own message, and the
 * caller is never handed a silent stream close.
 */
export function internalFromUnknown(rpc: string, error: unknown): ConnectError {
  if (error instanceof ConnectError) return error;
  const detail = error instanceof Error ? error.message : String(error);
  return new ConnectError(`shim.v1.${rpc}: ${detail}`, Code.Internal);
}

// ---------------------------------------------------------------------------
// GetForkPoint / ForkSession
// ---------------------------------------------------------------------------

/** A record token as the wire carries it. */
function forkRecordToken(uuid: string): shimv1.ForkRecordToken {
  return create(shimv1.ForkRecordTokenSchema, { value: uuid });
}

/** The fork point the engine named, or why it could not name one. */
export function forkPointAnswered(answer: ForkPointAnswer): shimv1.GetForkPointResponse {
  if (answer.kind === "unresolved" || answer.kind === "nothing_finished") {
    const cause: shimv1.GetForkPointFailure["cause"] =
      answer.kind === "unresolved"
        ? { case: "unresolved", value: create(shimv1.GetForkPointUnresolvedSchema, {}) }
        : { case: "nothingFinished", value: create(shimv1.GetForkPointNothingFinishedSchema, {}) };
    return create(shimv1.GetForkPointResponseSchema, {
      result: {
        case: "failure",
        value: create(shimv1.GetForkPointFailureSchema, { detail: answer.detail, cause }),
      },
    });
  }
  let extent: shimv1.ForkPoint["extent"];
  switch (answer.kind) {
    case "whole":
      extent = { case: "whole", value: create(shimv1.ForkPointWholeSchema, {}) };
      break;
    case "through_record":
      extent = {
        case: "throughRecord",
        value: create(shimv1.ForkPointThroughRecordSchema, { record: forkRecordToken(answer.recordUuid) }),
      };
      break;
    case "before_record":
      extent = {
        case: "beforeRecord",
        value: create(shimv1.ForkPointBeforeRecordSchema, { record: forkRecordToken(answer.recordUuid) }),
      };
      break;
  }
  return create(shimv1.GetForkPointResponseSchema, {
    result: {
      case: "success",
      value: create(shimv1.GetForkPointSuccessSchema, {
        point: create(shimv1.ForkPointSchema, { extent }),
        through: create(conversationv1.ConversationThroughSchema, { atMs: BigInt(answer.throughMs) }),
        uninheritedTurns: answer.uninherited.map((turn) => create(conversationv1.TurnIdSchema, { value: turn })),
      }),
    },
  });
}

/** What became of a fork, as ForkSession answers it. */
export function forkSessionAnswered(outcome: ForkSessionOutcome): shimv1.ForkSessionResponse {
  if (outcome.kind === "forked") {
    return create(shimv1.ForkSessionResponseSchema, {
      result: {
        case: "success",
        value: create(shimv1.ForkSessionSuccessSchema, {
          vendorSessionId: outcome.vendorSessionId,
          parentBook: mainAgentId(outcome.parentBook),
        }),
      },
    });
  }
  return forkSessionRefused(outcome.kind, outcome.detail);
}

/** The causes a fork is refused for. */
export type ForkSessionRefusal =
  | "unknown_session"
  | "record_absent"
  | "parent_book_unknown"
  | "already_started"
  | "vendor_failed"
  | "import_failed";

/** A refused fork: nothing was written. */
export function forkSessionRefused(cause: ForkSessionRefusal, detail: string): shimv1.ForkSessionResponse {
  let arm: shimv1.ForkSessionFailure["cause"];
  switch (cause) {
    case "unknown_session":
      arm = { case: "unknownSession", value: create(shimv1.ForkSessionUnknownSessionSchema, {}) };
      break;
    case "record_absent":
      arm = { case: "recordAbsent", value: create(shimv1.ForkSessionRecordAbsentSchema, {}) };
      break;
    case "parent_book_unknown":
      arm = { case: "parentBookUnknown", value: create(shimv1.ForkSessionParentBookUnknownSchema, {}) };
      break;
    case "already_started":
      arm = { case: "alreadyStarted", value: create(shimv1.ForkSessionAlreadyStartedSchema, {}) };
      break;
    case "vendor_failed":
      arm = { case: "vendorFailed", value: create(shimv1.ForkSessionVendorFailedSchema, {}) };
      break;
    case "import_failed":
      arm = { case: "importFailed", value: create(shimv1.ForkSessionImportFailedSchema, {}) };
      break;
  }
  return create(shimv1.ForkSessionResponseSchema, {
    result: { case: "failure", value: create(shimv1.ForkSessionFailureSchema, { detail, cause: arm }) },
  });
}
