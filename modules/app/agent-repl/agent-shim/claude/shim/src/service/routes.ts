/**
 * service/routes.ts — the shim.v1 service implementation: one handler per rpc.
 *
 * A handler does exactly three things, in this order, and nothing else:
 *
 *   1. VALIDATE the request (`validate/`), which throws `InvalidArgument` on
 *      anything illegal, so the engine never sees a malformed message;
 *   2. DELEGATE to exactly one {@link Engine} method;
 *   3. YIELD what comes back, unchanged.
 *
 * No handler builds a response of its own, and no handler contains a branch on
 * session state — that lives in the engine, which is the only thing that knows
 * it. The single exception is the workflow trio, which has no engine method at
 * all (workflow is kicked) and answers `Unimplemented` from here.
 *
 * Streaming handlers yield the engine's iterable through. A refused OPEN
 * surfaces as the ConnectError the engine threw, which the transport turns into
 * the stream's error — the only way a stream can express a refusal, since its
 * response type is the frame it streams.
 */
import type { ConnectRouter } from "@connectrpc/connect";
import { bindLog } from "../log.js";
import type { Engine } from "../engine/engine.js";
import { shimv1 } from "../proto.js";
import { internalFromUnknown, unimplemented } from "./failures.js";
import {
  validateDetachForegroundRequest,
  validateForkSessionRequest,
  validateGetForkPointRequest,
  validateHibernateRequest,
  validateRetryVendorErrorNowRequest,
  validateNetworkChangedRequest,
  validateReviseResponseRequest,
  validateSendKeepaliveRequest,
  validateDescribeCarryRequest,
  validateDetachSessionRequest,
  validateKillSessionRequest,
  validateKillTurnRequest,
  validateReadTranscriptsRequest,
  validateResolvePeerDeliveryRequest,
  validateResolveVendorTaskRequest,
  validateRollBackSessionRequest,
  validateSetSessionAutoCompactionRequest,
  validateSetSessionEffortRequest,
  validateSetSessionModelRequest,
  validateSetSessionPermissionModeRequest,
  validateSetSessionRemoteControlRequest,
  validateStartSessionRequest,
  validateSummarizeConversationRequest,
  validateStartTurnRequest,
  validateStopBashRequest,
  validateUpdateAgentRequest,
  validateWatchAgentRequest,
  validateWatchBashRequest,
  validateWatchSessionRequest,
} from "./validate/requests.js";

const LOGGER = bindLog("shim.service.routes", { component: "shim-routes", operation: "shim.service.route" });

/** Refuse workflow verb RPC, which this wave does not implement: one record, one site, for all three verbs. */
function refusedWorkflowVerb(rpc: string): Error {
  LOGGER.debug({ rpc }, "refused a workflow verb: workflow is not implemented in this wave");
  return unimplemented(rpc);
}

/** Record that a verb was entered, before anything can refuse it. */
function entered(rpc: string): void {
  LOGGER.debug({ boundary: "entered" }, "serving shim.v1.{rpc}", { rpc });
}

/**
 * Answer one unary rpc, mapping an UNANTICIPATED exception to a logged
 * `Internal` that carries its detail.
 *
 * A `ConnectError` is a refusal the shim meant to make and travels unchanged.
 * Anything else is a defect: without this the transport answers a bare
 * `[internal] internal error` and the evidence dies inside the process.
 */
async function answering<T>(rpc: string, act: () => Promise<T>): Promise<T> {
  try {
    const response = await act();
    LOGGER.debug({ boundary: "completed" }, "completed shim.v1.{rpc}", { rpc });
    return response;
  } catch (error) {
    throw reportUnhandled(rpc, error);
  }
}

/**
 * Serve one server-stream rpc under the same rule.
 *
 * A stream's response type is the frame it carries, so a refusal — anticipated
 * or not — can only reach the caller as the stream's error. Letting an
 * unanticipated one through unmapped closes the stream with no detail at all.
 */
async function* streaming<T>(
  rpc: string,
  frames: () => AsyncIterable<T>,
  signal: AbortSignal,
): AsyncIterable<T> {
  try {
    yield* frames();
    LOGGER.debug({ boundary: "completed" }, "completed shim.v1.{rpc} stream", { rpc });
  } catch (error) {
    throw reportUnhandled(rpc, error, signal);
  }
}

/**
 * A write that failed because the PEER's stream is already gone.
 *
 * Node raises `ERR_HTTP2_INVALID_STREAM` ("The stream has been destroyed") when
 * the adapter writes a frame onto a stream the peer has already reset. That is
 * not an exception nobody anticipated: it is the other half of the cancel
 * `recordStreamReset` in `service/server.ts` has just recorded at info — every workspace the
 * daemon closes cancels its two standing watches on the way out, and the frame
 * this side had already produced for that watch lands after the reset.
 *
 * Matched on the code first, which is the contract Node states, and on the
 * message only as the fallback for a wrapper that carried the text without the
 * code.
 *
 * Exported so the classification is testable for the races no suite can time
 * from a real peer.
 */
export function peerStreamGone(error: unknown, signal: AbortSignal | undefined): boolean {
  if (!(error instanceof Error)) return false;
  const code = (error as NodeJS.ErrnoException).code;
  if (code === "ERR_HTTP2_INVALID_STREAM") return true;
  if (error.message.includes("The stream has been destroyed")) return true;
  // THE HTTP/1.1 HALF OF THE SAME RACE. A consumer that cancels a stream over
  // HTTP/1.1 closes the response, and a frame already produced for it is
  // written onto the destroyed response: Node answers `ERR_STREAM_DESTROYED`
  // (or `ERR_STREAM_WRITE_AFTER_END`). These codes name only that a stream is
  // gone, not who ended it, so they count as a departure ONLY when the call's
  // own signal has aborted — the transport's statement that the call closed.
  return (
    signal?.aborted === true && (code === "ERR_STREAM_DESTROYED" || code === "ERR_STREAM_WRITE_AFTER_END")
  );
}

/**
 * Log an unanticipated exception once, at the boundary, and type it.
 *
 * A PEER'S DEPARTURE IS EXPLAINED, NEVER MOURNED, which is the same rule
 * `service/server.ts` applies to the reset itself. Reporting a write onto a
 * cancelled stream as "an exception no handler anticipated" — with a stack —
 * made every ordinary consumer departure look like a defect of this service's,
 * and buried the exceptions that ARE defects among them. The departure is still
 * RECORDED, because a stream ending mid-serve is a fact the log is the only
 * place to learn it, and the error still travels to the caller unchanged: the
 * mapping below is untouched, so nothing that DOES have a listener is silenced.
 */
function reportUnhandled(rpc: string, error: unknown, signal?: AbortSignal): unknown {
  const mapped = internalFromUnknown(rpc, error);
  if (mapped !== error) {
    if (peerStreamGone(error, signal)) {
      LOGGER.info(
        {
          
          detail: mapped.rawMessage,
          reason: "the peer destroyed the stream before this frame reached it; it had already stopped consuming",
        },
        "shim.v1.{rpc} was writing to a stream its peer had already destroyed", { rpc },
      );
      return mapped;
    }
    LOGGER.error(
      {
        
        detail: mapped.rawMessage,
        stack: error instanceof Error ? error.stack : undefined,
      },
      "shim.v1.{rpc} threw an exception no handler anticipated", { rpc },
    );
  }
  return mapped;
}

/**
 * Register every shim.v1 handler against one engine.
 *
 * Returns the router callback `connectNodeAdapter` consumes, so the wiring is
 * testable without a socket: a suite can build a router transport over this and
 * drive all eighteen verbs in-process.
 */
export function shimRoutes(engine: Engine): (router: ConnectRouter) => void {
  return (router: ConnectRouter): void => {
    router.service(shimv1.Shim, {
      // ---- Session ----

      async startSession(request) {
        entered("StartSession");
        validateStartSessionRequest(request);
        return answering("StartSession", () => engine.startSession(request));
      },

      async summarizeConversation(request) {
        entered("SummarizeConversation");
        validateSummarizeConversationRequest(request);
        return answering("SummarizeConversation", () => engine.summarizeConversation(request));
      },

      async *watchSession(request, context) {
        entered("WatchSession");
        validateWatchSessionRequest(request);
        yield* streaming("WatchSession", () => engine.watchSession(request), context.signal);
      },

      async setSessionModel(request) {
        entered("SetSessionModel");
        validateSetSessionModelRequest(request);
        return answering("SetSessionModel", () => engine.setSessionModel(request));
      },

      async setSessionEffort(request) {
        entered("SetSessionEffort");
        validateSetSessionEffortRequest(request);
        return answering("SetSessionEffort", () => engine.setSessionEffort(request));
      },

      async setSessionAutoCompaction(request) {
        entered("SetSessionAutoCompaction");
        validateSetSessionAutoCompactionRequest(request);
        return answering("SetSessionAutoCompaction", () => engine.setSessionAutoCompaction(request));
      },

      async setSessionPermissionMode(request) {
        entered("SetSessionPermissionMode");
        validateSetSessionPermissionModeRequest(request);
        return answering("SetSessionPermissionMode", () => engine.setSessionPermissionMode(request));
      },

      async setSessionRemoteControl(request) {
        entered("SetSessionRemoteControl");
        validateSetSessionRemoteControlRequest(request);
        return answering("SetSessionRemoteControl", () => engine.setSessionRemoteControl(request));
      },

      async hibernate(request) {
        entered("Hibernate");
        validateHibernateRequest(request);
        return answering("Hibernate", () => engine.hibernate(request));
      },

      async sendKeepalive(request) {
        entered("SendKeepalive");
        validateSendKeepaliveRequest(request);
        return answering("SendKeepalive", () => engine.sendKeepalive(request));
      },
      async retryVendorErrorNow(request) {
        entered("RetryVendorErrorNow");
        validateRetryVendorErrorNowRequest(request);
        return answering("RetryVendorErrorNow", () => engine.retryVendorErrorNow(request));
      },
      async networkChanged(request) {
        entered("NetworkChanged");
        validateNetworkChangedRequest(request);
        return answering("NetworkChanged", () => engine.networkChanged(request));
      },

      async killSession(request) {
        entered("KillSession");
        validateKillSessionRequest(request);
        return answering("KillSession", () => engine.killSession(request));
      },

      async detachSession(request) {
        entered("DetachSession");
        validateDetachSessionRequest(request);
        return answering("DetachSession", () => engine.detachSession(request));
      },

      async describeCarry(request) {
        entered("DescribeCarry");
        validateDescribeCarryRequest(request);
        return answering("DescribeCarry", () => engine.describeCarry(request));
      },

      // ---- Agent ----

      async reviseResponse(request, context) {
        entered("ReviseResponse");
        validateReviseResponseRequest(request);
        // THE CALL'S LIFETIME IS THE REVISION'S: the daemon going away aborts
        // the side query, and nothing is written.
        return answering("ReviseResponse", () => engine.reviseResponse(request, context.signal));
      },

      async startTurn(request, context) {
        entered("StartTurn");
        validateStartTurnRequest(request);
        // THE CALLER'S SIGNAL RIDES IN: a StartTurn that waits behind the
        // shim's own keep-alive must stop waiting, undelivered, the moment
        // the daemon gives up on it (engine/turn.ts).
        return answering("StartTurn", () => engine.startTurn(request, context.signal));
      },

      async *watchAgent(request, context) {
        entered("WatchAgent");
        validateWatchAgentRequest(request);
        yield* streaming("WatchAgent", () => engine.watchAgent(request, context.signal), context.signal);
      },

      async updateAgent(request) {
        entered("UpdateAgent");
        validateUpdateAgentRequest(request);
        return answering("UpdateAgent", () => engine.updateAgent(request));
      },

      async killTurn(request) {
        entered("KillTurn");
        validateKillTurnRequest(request);
        return answering("KillTurn", () => engine.killTurn(request));
      },

      async rollBackSession(request) {
        entered("RollBackSession");
        validateRollBackSessionRequest(request);
        return answering("RollBackSession", () => engine.rollBackSession(request));
      },

      // ---- Detached work ----

      async *watchBash(request, context) {
        entered("WatchBash");
        validateWatchBashRequest(request);
        yield* streaming("WatchBash", () => engine.watchBash(request), context.signal);
      },

      async stopBash(request) {
        entered("StopBash");
        validateStopBashRequest(request);
        return answering("StopBash", () => engine.stopBash(request));
      },

      async detachForeground(request) {
        entered("DetachForeground");
        validateDetachForegroundRequest(request);
        return answering("DetachForeground", () => engine.detachForeground(request));
      },

      // ---- Workflow: IN the contract, NOT in this wave ----

      /**
       * WORKFLOW IS KICKED (ruled 2026-08-29). The three verbs answer
       * `Unimplemented` WITHOUT consulting an engine — there is no engine
       * method for them, so there is nothing to accidentally half-implement.
       * The request is not even validated: validating a verb that does not
       * exist would pretend it does.
       */
      getWorkflow() {
        entered("GetWorkflow");
        throw refusedWorkflowVerb("GetWorkflow");
      },

      // eslint-disable-next-line require-yield
      async *watchWorkflow() {
        entered("WatchWorkflow");
        throw refusedWorkflowVerb("WatchWorkflow");
      },

      stopWorkflow() {
        entered("StopWorkflow");
        throw refusedWorkflowVerb("StopWorkflow");
      },

      // ---- Reads ----

      /**
       * Every conversation filed under this shim's working directory: a READ
       * of what is already on disk, costing no query and no model call.
       */
      async readTranscripts(request) {
        entered("ReadTranscripts");
        validateReadTranscriptsRequest(request);
        return answering("ReadTranscripts", () => engine.readTranscripts(request));
      },

      /**
       * Which session received one cross-session message. A READ of the host's
       * one store, answerable by any running shim.
       */
      async resolvePeerDelivery(request) {
        entered("ResolvePeerDelivery");
        validateResolvePeerDeliveryRequest(request);
        return answering("ResolvePeerDelivery", () => engine.resolvePeerDelivery(request));
      },

      /**
       * Which agent of a session one vendor task id names. A READ of the host's
       * one store, like ResolvePeerDelivery.
       */
      async resolveVendorTask(request) {
        entered("ResolveVendorTask");
        validateResolveVendorTaskRequest(request);
        return answering("ResolveVendorTask", () => engine.resolveVendorTask(request));
      },

      // ---- Fork ----

      async getForkPoint(request) {
        entered("GetForkPoint");
        validateGetForkPointRequest(request);
        return answering("GetForkPoint", () => engine.getForkPoint(request));
      },

      async forkSession(request) {
        entered("ForkSession");
        validateForkSessionRequest(request);
        return answering("ForkSession", () => engine.forkSession(request));
      },
    });
  };
}
