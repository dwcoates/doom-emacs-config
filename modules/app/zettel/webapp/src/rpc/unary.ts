/**
 * callUnary — every verb the webapp calls goes through here.
 *
 * EVERY CLICK IS AN RPC, and every response is `oneof result { success |
 * error }`. Three things are therefore true of every call and are done once,
 * here, rather than at forty call sites:
 *
 *   - the response passes the deep unknown-field check before anything reads
 *     it, so a newer daemon's extra facts are a loud refusal rather than a
 *     silently incomplete screen;
 *   - the `result` oneof must be SET — an unset one is a malformed view, not
 *     an implicit success and not an implicit failure;
 *   - the call and its outcome ARM are logged once, by this layer, with the
 *     rpc name; the caller then switches the arm and renders the refusal at
 *     its own call site.
 *
 * WHAT IS NOT DONE HERE: the error arm is NOT thrown. A `<Method>Error` is an
 * ANSWER — the daemon refused, and the refusal renders at the clicked control.
 * Only a TRANSPORT failure throws, as a ConnectError the caller may report
 * through `ctx.failures`.
 *
 * EVERY CALL MADE WHILE THE PAGE'S IN-PLACE ADOPTION IS HELD WAITS BEHIND IT,
 * except the adoption call itself (`opts.isAdoption`, which the adoption
 * loop, lifecycle.ts, alone passes). A successor refuses every per-workspace rpc
 * `not_yet_adopted` until the adoption it holds completes, so a call sent
 * while the page's `AdoptWebWorkspace` is still being answered would be
 * refused for nothing the reader did (`ctx.awaitAdopted`, context.ts). A call
 * made with no adoption held goes out in the same synchronous step, as it
 * always has: the latch is set synchronously at the `transferred` push, so
 * reading it right before sending is sound.
 */
import { Code, ConnectError } from "@connectrpc/connect";
import type { DescMessage, Message } from "@bufbuild/protobuf";
import { createLogger } from "../log.js";
import { successorOf, workspaceMoved } from "./moved.js";
import { isWithheld } from "./withheld.js";
import { outageAnnounced, type FailureSink } from "../failure/sink.js";
import { clearClientFailures, reportClientFailure } from "./link.js";
import { MalformedView } from "./malformed.js";
import { assertNoUnknownFields, requireCase } from "./strict.js";
import type { ZettelClient } from "./client.js";
import { abandonedAtPageEnd, pageEnded } from "../page-teardown.js";

const log = createLogger("webapp.rpc.unary");

/** The slice of the context a unary call needs; the whole AppContext fits. */
export interface UnaryContext {
  readonly client: ZettelClient;
  /** Where the page's failures go; read for an announced outage. */
  readonly failures: FailureSink;
  /** Whether the page has gone quiet (the workspace moved to a successor). */
  isQuiesced(): boolean;
  /** Whether an in-place adoption is being answered now (context.ts). */
  isAdopting(): boolean;
  /**
   * Resolve once no in-place adoption is held (context.ts). Every call but
   * the adoption itself, made while one is held, waits on it before it is
   * sent. RPC names the waiting call in the log.
   */
  awaitAdopted(signal: AbortSignal | undefined, rpc?: string): Promise<void>;
}

/** What a single call may say of itself beyond its rpc (`callUnary`). */
export interface UnaryCallOptions {
  /**
   * The call IS the page's in-place adoption (`AdoptWebWorkspace`), which the
   * adoption latch must never hold: the latch waits for its answer.
   */
  readonly isAdoption?: boolean;
  /**
   * The caller's own cancel. `callUnary` hands it to the call it sends, so a
   * call the caller aborted is known for what it is: a cancel on purpose,
   * recorded at debug and filed nowhere, never a transport failure.
   */
  readonly signal?: AbortSignal;
}

/** What `callUnary` hands the call it sends: the caller's cancel, if any. */
export interface UnarySendOptions {
  readonly signal?: AbortSignal;
}

/**
 * What a call refused during the quiet window says.
 *
 * An `Unavailable` ConnectError rather than a new exception type, because every
 * call site already has a transport-failure branch that renders its ordinary
 * refusal at the clicked control — and that IS the honest account of what
 * happened: the daemon this page can reach is no longer serving this workspace.
 */
export const QUIESCED_MESSAGE = "transferring to the new daemon";

/**
 * The metadata marking a call refused locally during the quiet window. The
 * refusal is marked by type, as the daemon marks a withheld or handed-away
 * one, so a reader asks `isQuiescedRefusal` rather than matching the message.
 */
export const QUIESCED_HEADER = "Zettel-Quiesced";

/** Whether ERR is a call this page refused locally during its quiet window. */
export function isQuiescedRefusal(err: unknown): boolean {
  if (!(err instanceof ConnectError)) return false;
  const marked = err.metadata.get(QUIESCED_HEADER);
  return marked !== null && marked !== "";
}

/**
 * Whether ERR, a failure `callUnary` threw, is PLANNED rather than a fault:
 * the page's quiet window during a deploy handover, the workspace handed to a
 * successor, or a call withheld from a workspace that is not visible.
 * `callUnary` has already recorded each at INFO and raised what the page shows
 * for it (the move notice), so a caller that files transport failures on the
 * warning chip asks this first and files nothing for a planned one.
 */
export function isPlannedRefusal(err: unknown): boolean {
  return isQuiescedRefusal(err) || successorOf(err) !== undefined || isWithheld(err);
}

/**
 * Issue one verb. NAME is the rpc's own name ("SubmitPrompt") and rides every
 * log record; SCHEMA is the RESPONSE schema the strict check walks.
 */
export async function callUnary<Res extends Message>(
  ctx: UnaryContext,
  name: string,
  fn: (client: ZettelClient, send: UnarySendOptions) => Promise<Res>,
  schema: DescMessage,
  opts?: UnaryCallOptions,
): Promise<Res> {
  if (ctx.isQuiesced()) throw refusedQuiesced(name);
  // NO AWAIT AT ALL WITH NO ADOPTION HELD: the call goes out in this same
  // synchronous step, as every call did before the latch existed.
  if (opts?.isAdoption !== true && ctx.isAdopting()) {
    await ctx.awaitAdopted(opts?.signal, name);
    // The page may have gone quiet while the call waited (its adoption
    // failed, or the workspace moved on): the same local refusal.
    if (ctx.isQuiesced()) throw refusedQuiesced(name);
  }
  log.debug("calling {name}", { operation: "rpc.unary-call", context: { rpc: name } }, { name });
  let response: Res;
  try {
    response = await fn(ctx.client, { signal: opts?.signal });
  } catch (err) {
    // THE PAGE ENDED with the call in flight (page-teardown.ts): there is no
    // page left to answer, so nothing awaiting the call runs.
    if (pageEnded()) return abandonedAtPageEnd();
    // The transport failed, so there is no answer to switch on. Logged here,
    // once, by the layer that owns the call; rethrown as ConnectError so every
    // caller has one type to catch regardless of what the fetch threw.
    const connectError = ConnectError.from(err);
    const context = { rpc: name, code: connectError.code, cause: connectError.rawMessage };
    // THE CALLER CANCELLED THE CALL ON PURPOSE (its `opts.signal` aborted):
    // nothing failed, so it is DEBUG and files nothing; the caller, which
    // asked for the cancel, still sees the call end.
    if (opts?.signal?.aborted === true) {
      log.debug("{name} was cancelled by its caller", {
        operation: "rpc.unary-cancelled",
        context,
      }, { name });
      throw connectError;
    }
    // THE WORKSPACE WAS HANDED TO A SUCCESSOR (moved.ts successorOf): planned,
    // so it is INFO and files nothing; the page raises its move notice, and
    // the caller still renders its refusal.
    const successor = successorOf(connectError);
    if (successor !== undefined) {
      log.info("{name} was refused: the workspace was handed to {successor}", {
        operation: "rpc.unary-handed-away",
        context: { ...context, address: successor },
      }, { name, successor });
      workspaceMoved(successor);
      throw connectError;
    }
    // A CALL WITHHELD FROM A WORKSPACE THAT IS NOT VISIBLE is planned
    // (withheld.ts): INFO, nothing filed, and the caller renders its refusal.
    if (isWithheld(connectError)) {
      log.info("{name} was withheld: its workspace is not visible", {
        operation: "rpc.unary-withheld",
        context,
      }, { name });
      throw connectError;
    }
    // INSIDE AN ANNOUNCED OUTAGE a call the departing daemon could not serve
    // is the announcement coming true (outageAnnounced): INFO, and the caller
    // still renders its refusal.
    if (outageAnnounced(ctx.failures)) {
      log.info("{name} failed at the transport inside the daemon's announced outage: {message}", {
        operation: "rpc.unary-failed-announced",
        context,
      }, { name, message: connectError.message });
    } else {
      log.error("{name} failed at the transport: {message}", {
        operation: "rpc.unary-transport-failure",
        context,
      }, { name, message: connectError.message });
    }
    // THE FOOTER IS TOLD, and this is the one thing the old shape did not do:
    // a verb that never reached the daemon left a `.refusal` span the next
    // upsert destroyed, and nothing durable anywhere (the audit's N2 row 7).
    reportClientFailure("unary_transport", `${name}: ${connectError.rawMessage}`);
    throw connectError;
  }
  // THE DAEMON ANSWERED, so whatever this page believed about the link is
  // disproved -- by evidence, not by a redraw. See `clearClientFailures`.
  clearClientFailures();
  assertNoUnknownFields(schema, response);
  const arm = outcomeArm(schema, response, name);
  log.debug("{name} answered {arm}", {
    operation: "rpc.unary-answered",
    context: { rpc: name, outcome: arm },
  }, { name, arm });
  return response;
}

/**
 * The local refusal of a call NAME on a page that has gone quiet, recorded.
 *
 * REFUSED LOCALLY. The workspace has moved; sending anyway would spend a
 * round trip to be told the same thing by a daemon that has already released
 * it. A deploy handover is expected and the successor page carries on, so the
 * refusal is INFO; the caller renders its own refusal.
 */
function refusedQuiesced(name: string): ConnectError {
  log.info("{name} was not sent: {quiesced_message}", {
    operation: "rpc.unary-quiesced",
    context: { rpc: name },
  }, { name, quiesced_message: QUIESCED_MESSAGE });
  return new ConnectError(QUIESCED_MESSAGE, Code.Unavailable, { [QUIESCED_HEADER]: "1" });
}

/**
 * The `result` arm name, for the log record.
 *
 * A response WITHOUT a `result` oneof is legitimate (the duplex login stream's
 * messages, for instance), so the oneof is looked up on the SCHEMA rather than
 * assumed: present means it must be set, absent means there is no outcome arm
 * to name and the call is logged as `answered`.
 */
function outcomeArm(schema: DescMessage, response: Message, name: string): string {
  if (!schema.oneofs.some((oneof) => oneof.name === "result")) return "answered";
  const result = (response as { result?: { case?: string } }).result;
  if (result === undefined) {
    throw new MalformedView(`${name}Response.result`, "the result oneof is absent");
  }
  return requireCase(result, `${name}Response.result`).case;
}
