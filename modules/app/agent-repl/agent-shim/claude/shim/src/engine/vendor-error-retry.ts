/**
 * engine/vendor-error-retry.ts — retrying a main-agent turn the vendor ended on
 * a retryable API failure, or on an exhausted usage allowance.
 *
 * AGENT-REPL OWNS THE RETRY CADENCE (owner ruling, 2026-10-20). The vendor
 * runs with its own in-process API retries OFF (sdk/real-query.ts sets
 * `CLAUDE_CODE_MAX_RETRIES=0`), so a failed API call ends the turn at once and
 * every retry is made here, where the footer can count down to it and the
 * user can ask for it now (shim.v1.RetryVendorErrorNow).
 *
 * THE RULE.
 *
 * - A RETRYABLE API FAILURE is retried every
 *   {@link VENDOR_ERROR_RETRY_INTERVAL_MS} for
 *   {@link VENDOR_ERROR_RETRY_WINDOW_MS}. It qualifies when the turn's
 *   terminal is `AgentFailure.api_request_failed` of a kind waiting can cure
 *   ({@link isRetryableApiFailure}): an overload, the API's own error, a
 *   connection that never reached the API, a failure with no status, or a
 *   status the vendor itself retries. The window is measured from the chain's first failure; a retry
 *   that would start past it is not made. A refusal of the request itself (a
 *   400, an auth, permission or billing refusal) is never retried.
 * - AN EXHAUSTED USAGE ALLOWANCE IS NEVER RETRIED ON THAT CADENCE: asking
 *   before the allowance resets cannot succeed. A usage-limit failure (a 429,
 *   `blocking_limit`, `rapid_refill_breaker`: the set the daemon's footer
 *   calls `usage_limit`) reads the account's usage windows afresh (the sample
 *   the footer's session and weekly figures are drawn from), and the retry is
 *   made at the moment the exhausted window resets: the five-hour session
 *   window, or a weekly one. Should the vendor still refuse once that moment
 *   has passed, the retry repeats every {@link VENDOR_ERROR_RETRY_INTERVAL_MS}
 *   for {@link USAGE_LIMIT_RETRY_TAIL_MS} after it. A 429 with no exhausted
 *   window on record is a passing rate limit, retried by the rule above.
 * - EVERY RETRY asks the main agent to continue, as an adopted turn of the
 *   shim's own (engine/session.ts `deliverShimPrompt`).
 * - THE SCHEDULE IS STATED, whole, every time it changes
 *   (conversation.v1.SessionVendorErrorRetry): the retry made next, when, and
 *   the failure it retries; the retry being made, stated at the code point
 *   that makes it, just before its prompt is delivered, so "retrying now" is
 *   the attempt itself and not a countdown reaching zero; or none, while no
 *   retry is due or the latest is running as a turn.
 * - A RETRY CAN BE MADE AT ONCE ({@link VendorErrorRetry.retryNow}): the
 *   pending one is delivered now instead of at its instant.
 * - A FAILURE THAT NEVER REACHED THE API WAITS FOR THE NETWORK, NOT A TIMER
 *   (2026-11-08). An `unreachable` failure, or any retryable failure that
 *   ends a turn while the session's network fault stands, is retried by no
 *   timer: the retry waits on a LATCH, {@link VendorErrorRetry.networkRecovered},
 *   which the session fires the moment the network fault resolves (the
 *   reachability probe's answer, or a request reaching the vendor). During
 *   the 14:00-14:16 DNS outage the 30s timer fired 32 retries per workspace,
 *   each an adopted turn that failed at once, so every workspace read as a
 *   running turn instead of its network fault, and held the user's prompts
 *   behind a turn they could never join. Waiting on the latch makes that
 *   impossible rather than rarer: while the fault stands no retry turn
 *   exists at all. The latch is guaranteed to have a firer: a retry that
 *   waits for the network stands the fault itself when it does not stand
 *   yet ({@link VendorErrorRetryDeps.network}), and a standing fault is
 *   probed until it resolves (engine/network-resume.ts). The wait counts
 *   against no window: the fault has none, and the vendor-error window
 *   restarts at the next failure that reached the API. A retry already
 *   waiting out its interval when the fault opens moves onto the latch too
 *   ({@link VendorErrorRetry.networkFaultOpened}).
 * - A PROMPT SUBMITTED DURING THE WAIT TAKES THE SESSION (as below), and is
 *   sent at once: the daemon holds no prompt behind a retry agent-repl owns
 *   (daemon resolve/footer/vendorblock.go). It fails the same way while the
 *   network is down, which opens a fresh chain waiting on the same latch, so
 *   the one retry made when the network returns continues the user's prompt.
 *   No retry turn ever stands for the prompt to be held behind.
 * - THE API COMING BACK MAKES THE RETRY AT ONCE
 *   ({@link VendorErrorRetry.networkRecovered}): a vendor-error retry waiting
 *   out its interval is made the moment the network probe reaches the API
 *   again, instead of at the interval's end (2026-10-21: the API answered 7s
 *   after the failure, and the retry waited 23s more). A usage-limit retry is
 *   not: reaching the API does not reset an allowance.
 * - THE CHAIN ENDS on the first retry turn that ends any other way (answered,
 *   interrupted, a failure neither rule retries), on a prompt someone else
 *   submits (the session is theirs again; a prompt of theirs that fails the
 *   same way opens a fresh chain), and at stand-down. A chain the shim's
 *   stand-down or death cuts is not lost: the daemon reads the schedule this
 *   shim stated, and a departure it did not leave to the user owes the
 *   workspace the failed turn's resumption, which the next session pays
 *   (daemon promptqueue `oweRetry`).
 * - ONE TIMER, and it exists only while a retry is due at an instant.
 */
import { create } from "@bufbuild/protobuf";
import { bindLog, type LogMessage } from "../log.js";
import { conversationv1, shimv1 } from "../proto.js";
import type { KeepaliveScheduler } from "./keepalive.js";
import type { ShimPromptDelivery } from "./shim-prompt.js";
import { vendorErrorRetryPrompt } from "./vendor-error-retry-prompt.js";

const LOGGER = bindLog("shim.engine.vendor-error-retry", { component: "shim-engine-vendor-error-retry", operation: "shim.engine.vendor_error_retry" });

/** How long after a failed turn the next retry is delivered (owner ruling, 2026-10-20). */
export const VENDOR_ERROR_RETRY_INTERVAL_MS = 30 * 1_000;

/** How long after the chain's first failure the shim keeps retrying. */
export const VENDOR_ERROR_RETRY_WINDOW_MS = 2 * 60 * 60 * 1_000;

/** How long after an exhausted window's reset the shim keeps retrying. */
export const USAGE_LIMIT_RETRY_TAIL_MS = 30 * 60 * 1_000;

/**
 * How soon a retry that found the main agent busy (a keep-alive, a turn the
 * vendor started on its own, a rollback) asks again.
 */
export const VENDOR_ERROR_RETRY_BUSY_MS = 5_000;

/**
 * The vendor's newest rate-limit event for one account window, as the session
 * last saw it (`rate_limit_event`'s `rate_limit_info`). No usage is sampled:
 * the event is the vendor's own statement that a window refused or allowed a
 * request, and when it resets.
 */
export interface RateLimitReading {
  /** The vendor's own name for the window (`seven_day`, `seven_day_opus`, ...). */
  readonly name: string;
  readonly status: "allowed" | "allowed_warning" | "rejected";
  /** When the window resets, epoch ms; absent when the event named none. */
  readonly resetsAtMs?: number;
}

/** The retry the chain makes next, as the session stream states it. */
export interface ScheduledRetry {
  /** Which retry of the chain it is, 1-based. */
  readonly attempt: number;
  /** When it is made, epoch ms. */
  readonly atMs: number;
  /** The failure it retries, in the vendor's words. */
  readonly status: string;
}

/** The retry being made now, stated just before its prompt is delivered. */
export interface AttemptingRetry {
  readonly attempting: true;
  /** Which retry of the chain it is, 1-based. */
  readonly attempt: number;
  /** The failure it retries, in the vendor's words. */
  readonly status: string;
}

/** The retry that waits for the network to return: it has no instant. */
export interface AwaitingNetworkRetry {
  readonly awaitingNetwork: true;
  /** Which retry of the chain it is, 1-based. */
  readonly attempt: number;
  /** The failure it retries, in the vendor's words. */
  readonly status: string;
}

/**
 * A chain that ended before it made the retry its failed turn's terminal
 * promised (conversation.v1.SessionVendorErrorRetryAbandoned): the failure
 * stands, and the feed draws it.
 */
export interface AbandonedRetry {
  readonly abandoned: true;
  /** The failed turn whose terminal promised the retry. */
  readonly failedTurn: string;
  /** Why the retry was never made. */
  readonly cause: string;
}

/**
 * The retry as the session stream states it: scheduled, waiting for the
 * network, being made, or abandoned.
 */
export type StatedRetry = ScheduledRetry | AwaitingNetworkRetry | AttemptingRetry | AbandonedRetry;

/**
 * The retry a failed terminal promises (conversation.v1.AgentFailure
 * `retry_promised`): which retry of the chain follows it.
 */
export interface RetryPromise {
  readonly attempt: number;
}

/** What asking for the retry now came to (shim.v1.RetryVendorErrorNow). */
export type RetryNowOutcome =
  /** The retry was delivered: the main agent continues the failed turn. */
  | { readonly kind: "retried" }
  /** No retry was scheduled. */
  | { readonly kind: "nothing_scheduled" }
  /** The main agent was busy; the retry asks again shortly. */
  | { readonly kind: "busy"; readonly detail: string }
  /** The retry could not be made and the chain ended. */
  | { readonly kind: "ended"; readonly detail: string };

/** Everything {@link VendorErrorRetry} does not own. */
export interface VendorErrorRetryDeps {
  /** Submits the retry prompt as the main agent's next turn. */
  readonly deliver: (prompt: string) => Promise<ShimPromptDelivery>;
  /** States the schedule on the session stream, whole: the next retry, the one being made, or none. */
  readonly state: (stated: StatedRetry | undefined) => void;
  /**
   * Told whenever a chain opens (true) or ends (false): while one stands the
   * failed turn's work is owed, which the session states as busy.
   */
  readonly standing: (stands: boolean) => void;
  /** The newest rate-limit event the session has seen for each window. */
  readonly readLimits: () => readonly RateLimitReading[];
  /** The session's network fault, which a retry waiting for the network waits on. */
  readonly network: {
    /** Whether the session's network fault stands. */
    readonly faultStands: () => boolean;
    /** Stand the network fault, so it is probed until it resolves and fires the latch. */
    readonly standFault: (detail: string) => void;
  };
  readonly nowMs: () => number;
  readonly scheduler: KeepaliveScheduler;
}

/** Which allowance an exhausted window is. */
export type AllowanceWindow = "session" | "weekly";

/** An exhausted usage window and when it resets. */
export interface ExhaustedWindow {
  readonly window: AllowanceWindow;
  /** The vendor's own name for the window (`five_hour`, `seven_day`, ...). */
  readonly name: string;
  readonly resetsAtMs: number;
}

/** The allowance a vendor window belongs to, absent for one no usage limit exhausts. */
function allowanceOf(name: string): AllowanceWindow | undefined {
  if (name === "five_hour") return "session";
  if (name.startsWith("seven_day")) return "weekly";
  return undefined;
}

/**
 * The refused window that resets LAST, or absence when no window's newest
 * event refused and is still to reset at NOW_MS. Every refused window must
 * reset before a request can be served, so the latest reset is the first
 * moment worth asking.
 */
export function exhaustedWindow(readings: readonly RateLimitReading[], nowMs: number): ExhaustedWindow | undefined {
  let latest: ExhaustedWindow | undefined;
  for (const reading of readings) {
    const window = allowanceOf(reading.name);
    if (window === undefined || reading.status !== "rejected" || reading.resetsAtMs === undefined) continue;
    if (reading.resetsAtMs <= nowMs) continue;
    if (latest === undefined || reading.resetsAtMs > latest.resetsAtMs) {
      latest = { window, name: reading.name, resetsAtMs: reading.resetsAtMs };
    }
  }
  return latest;
}

/** How a chain is retrying. */
type Mode =
  /** Every interval, until the window from the chain's first failure closes. */
  | { readonly kind: "vendor_error"; readonly sinceMs: number }
  /** At the exhausted window's reset, then every interval until the tail closes. */
  | { readonly kind: "usage_limit"; readonly window: ExhaustedWindow; readonly untilMs: number }
  /** When the session's network fault resolves: no timer, no window. */
  | { readonly kind: "network" };

/** One run of retries, from the first qualifying failure until it ends. */
interface Chain {
  /** Per-process generation, so every record names which chain. */
  readonly id: number;
  mode: Mode | undefined;
  /** How many retries this chain delivered. */
  retries: number;
  /** The latest failure the chain retries, in the vendor's words. */
  status: string;
  /** The shim turn the latest delivered retry opened, while it runs. */
  awaiting?: string;
  /**
   * The latest failed turn whose terminal promised a retry: the one an
   * abandonment names. Unset until a failure with a shim turn is promised.
   */
  promisedTurn?: string;
}

/** How a chain that may have promised a retry ends without making it. */
interface ChainAbandonment {
  /** The record's message. */
  readonly why: LogMessage;
  /** Why the retry was never made, stated on the abandonment. */
  readonly cause: string;
  /** The record's level. */
  readonly level: "info" | "error";
  /** The record's further fields. */
  readonly fields: Record<string, unknown>;
}

/** What one failed turn's terminal says to the retry. */
interface Failure {
  readonly turnId: string | undefined;
  /** Whether the failure is an API failure waiting can cure. */
  readonly retryable: boolean;
  /** Whether the failure is a usage limit. */
  readonly usageLimit: boolean;
  /** Whether the failure is a request that never reached the API. */
  readonly unreachable: boolean;
  /** The failure, in the vendor's words. */
  readonly status: string;
}

/** The shim's one vendor-error retry state. */
export class VendorErrorRetry {
  private chain: Chain | undefined;
  private nextChainId = 1;
  private handle: unknown;
  /** The retry stated: the one the timer makes, the one the network's return makes, or the one being made. */
  private pending: StatedRetry | undefined;
  /** Whether the pending retry waits on the network latch rather than a timer. */
  private latched = false;
  private stopped = false;

  constructor(private readonly deps: VendorErrorRetryDeps) {}

  /** Whether a chain stands. */
  standing(): boolean {
    return this.chain !== undefined;
  }

  /** Whether a retry is scheduled at an instant. */
  scheduled(): boolean {
    return this.handle !== undefined;
  }

  /** Whether a retry waits for the network to return. */
  awaitingNetwork(): boolean {
    return this.latched;
  }

  /**
   * A non-keep-alive vendor turn ended. TURN_ID is the shim turn its result
   * answered (`undefined` for one that answered none of ours); FRAME is its
   * terminal.
   *
   * Answers the retry the terminal PROMISES, decided here before the terminal
   * is written, so the terminal itself states it (AgentFailure
   * `retry_promised`): set when a chain stands after the decision and the
   * failed turn is one of ours, so an abandonment can name it. Absent when
   * nothing retries the failure, the chain gave up at it, or the turn
   * answered none of ours.
   */
  turnEnded(turnId: string | undefined, frame: conversationv1.AgentFrame): RetryPromise | undefined {
    const decided = this.decide(turnId, frame);
    const chain = this.chain;
    // ONLY A RETRY BRANCH PROMISES, and only while its chain still stands: a
    // branch that gave up at this failure ended the chain.
    if (decided !== "retried" || chain === undefined || turnId === undefined) return undefined;
    chain.promisedTurn = turnId;
    const promise = { attempt: chain.retries + 1 };
    LOGGER.info(
      { chain: chain.id, turn_id: turnId, attempt: promise.attempt, decided },
      "the failed turn's terminal promises agent-repl's retry; the feed draws no failure for it",
    );
    return promise;
  }

  /**
   * The retry rule for one ended turn. Answers `retried` when a retry branch
   * took the failure (which may still have given up at it), and otherwise
   * why no branch did.
   */
  private decide(turnId: string | undefined, frame: conversationv1.AgentFrame): string {
    if (this.stopped) return "stopped";
    const chain = this.chain;
    // ANOTHER TURN'S END says nothing about a standing chain: the retry it is
    // waiting to deliver, or the one it delivered, is still its own.
    if (chain !== undefined && (chain.awaiting === undefined || chain.awaiting !== turnId)) return "another_turn";
    const failure: Failure = {
      turnId,
      retryable: isRetryableApiFailure(frame),
      usageLimit: isUsageLimit(frame),
      unreachable: isUnreachable(frame),
      status: failureStatus(frame),
    };
    if (!failure.retryable && !failure.usageLimit) {
      if (chain === undefined) return "not_retried";
      this.end(chain, LOGGER.message("the retried turn ended without a failure agent-repl retries"), {
        turn_id: turnId,
        outcome: frame.result.case === "failure" ? `failure.${String(frame.result.value.failure.case)}` : "success",
      });
      return "chain_ended";
    }
    const retrying = chain ?? this.open(failure);
    retrying.awaiting = undefined;
    retrying.status = failure.status;
    if (failure.usageLimit) {
      this.readAllowance(retrying, failure);
      return "retried";
    }
    // A FAILURE THE NETWORK CAUSED waits for the network: the turn's own
    // `unreachable` kind, or a standing fault. The fault is read here, after
    // the turn's every message was read for reach (engine/session.ts reads a
    // message's reach before its terminal), so a fault standing now means the
    // turn's last word was that the API could not be reached.
    const faultStands = this.deps.network.faultStands();
    if (failure.unreachable || faultStands) {
      this.awaitNetwork(retrying, failure, faultStands);
      return "retried";
    }
    this.retryVendorError(retrying, failure);
    return "retried";
  }

  /** Someone else submitted a prompt: the session is theirs again. */
  promptSubmitted(turnId: string): void {
    const chain = this.chain;
    if (chain === undefined) return;
    this.end(chain, LOGGER.message("a prompt was submitted; the retry chain yields to it"), { turn_id: turnId });
  }

  /** Stand down: cancel the timer and abandon the chain. */
  stop(reason: string): void {
    if (this.stopped) return;
    this.stopped = true;
    const chain = this.chain;
    if (chain === undefined) return;
    const why = LOGGER.message("the shim is standing down; the failed turn keeps its failure");
    this.abandon(chain, { why, cause: reason, level: "info", fields: { reason } }, () => this.end(chain, why, { reason }));
  }

  /**
   * Make the pending retry NOW rather than at its instant (the user asked,
   * shim.v1.RetryVendorErrorNow). With none pending there is nothing to make:
   * no chain stands, its usage is still being read, or its latest retry is
   * already running as a turn.
   */
  async retryNow(): Promise<RetryNowOutcome> {
    const chain = this.chain;
    if (this.stopped || chain === undefined || (this.handle === undefined && !this.latched)) {
      LOGGER.info(
        { chain: chain?.id ?? 0, standing: chain !== undefined, awaiting: chain?.awaiting ?? "" },
        "a retry was asked for now, and none is scheduled",
      );
      return { kind: "nothing_scheduled" };
    }
    this.cancelTimer();
    this.latched = false;
    LOGGER.info({ chain: chain.id, attempt: chain.retries + 1 }, "a retry was asked for now; agent-repl makes it at once");
    return this.retry(chain);
  }

  /**
   * The network probe reached the API again (engine/network-resume.ts
   * `recovered`). A retry waiting for the network is made now (the latch,
   * {@link networkFaultResolved}); a vendor-error retry waiting out its
   * interval is made now too; a usage-limit retry keeps its instant, and with
   * none pending there is nothing to make.
   */
  networkRecovered(): void {
    if (this.fireLatch("the reachability probe answered")) return;
    const chain = this.chain;
    if (this.stopped || chain === undefined || this.handle === undefined) return;
    if (chain.mode?.kind !== "vendor_error") {
      LOGGER.debug({ chain: chain.id, mode: chain.mode?.kind ?? "" }, "the API is reachable again; a usage-limit retry keeps its instant");
      return;
    }
    this.cancelTimer();
    LOGGER.info({ chain: chain.id, attempt: chain.retries + 1 }, "the API is reachable again; agent-repl makes the scheduled retry at once");
    void this.retry(chain);
  }

  /**
   * The session's network fault OPENED. A vendor-error retry waiting out its
   * interval moves onto the latch: its timer would fire one retry into the
   * outage, which could only fail unreachable and then wait on the latch
   * anyway, and while it ran the workspace read as a running turn instead of
   * its network fault. The retry is made when the fault resolves. A
   * usage-limit retry keeps its instant, since what it waits for is the
   * allowance's reset, and a retry already running as a turn, or one already
   * on the latch, has no timer to move.
   */
  networkFaultOpened(): void {
    const chain = this.chain;
    if (this.stopped || chain === undefined || this.handle === undefined) return;
    if (chain.mode?.kind !== "vendor_error") {
      LOGGER.debug(
        { chain: chain.id, mode: chain.mode?.kind ?? "" },
        "the network fault opened; a retry not on the vendor-error cadence keeps its instant",
      );
      return;
    }
    this.latch(chain);
    LOGGER.info(
      { chain: chain.id, attempt: chain.retries + 1 },
      "the network fault opened while a retry waited out its interval; agent-repl makes it when the fault resolves, on no timer",
    );
  }

  /**
   * THE LATCH: the session's network fault resolved because a request
   * reached the vendor. Only a retry waiting for the network is made; a
   * vendor-error retry on its interval keeps it, since a request getting
   * through says nothing about the failure that interval waits out.
   */
  networkFaultResolved(): void {
    this.fireLatch("a request reached the vendor");
  }

  /**
   * Make the retry waiting for the network, EXACTLY ONCE: the latch is
   * cleared before the retry is made, so a second resolution finds nothing
   * waiting. Answers whether a retry was waiting.
   */
  private fireLatch(how: string): boolean {
    const chain = this.chain;
    if (this.stopped || chain === undefined || !this.latched) return false;
    this.latched = false;
    LOGGER.info(
      { chain: chain.id, attempt: chain.retries + 1, how },
      "the network fault resolved; agent-repl makes the retry that waited for the network",
    );
    void this.retry(chain);
    return true;
  }

  private open(failure: Failure): Chain {
    const opened: Chain = { id: this.nextChainId++, mode: undefined, retries: 0, status: failure.status };
    this.chain = opened;
    this.deps.standing(true);
    LOGGER.info(
      { chain: opened.id, turn_id: failure.turnId ?? "", retryable: failure.retryable, usage_limit: failure.usageLimit },
      "the turn ended on a failure agent-repl retries; a retry chain opened",
    );
    return opened;
  }

  /**
   * Wait for the network: no timer, the latch. When the fault does not stand
   * yet (the turn's `unreachable` kind decided first), stand it, so the probe
   * loop runs and the latch is certain to be fired by its answer.
   */
  private awaitNetwork(chain: Chain, failure: Failure, faultStands: boolean): void {
    if (!faultStands) {
      LOGGER.info(
        { chain: chain.id, turn_id: failure.turnId ?? "" },
        "the turn failed to reach the API while no network fault stood; the retry stands it so the API is probed",
      );
      this.deps.network.standFault(failure.status);
    }
    this.latch(chain);
    LOGGER.info(
      { chain: chain.id, turn_id: failure.turnId ?? "", retries: chain.retries, unreachable: failure.unreachable, fault_stood: faultStands },
      "the turn failed because the API could not be reached; agent-repl retries it when the network fault resolves, on no timer",
    );
  }

  /**
   * Put CHAIN's next retry on the network latch: no timer, the network mode,
   * and the schedule stated as waiting for the network. The one way a retry
   * comes to wait for the network, whether its turn failed unreachable or the
   * fault opened while it waited out its interval.
   */
  private latch(chain: Chain): void {
    this.cancelTimer();
    chain.mode = { kind: "network" };
    this.latched = true;
    this.pending = { awaitingNetwork: true, attempt: chain.retries + 1, status: chain.status };
    this.deps.state(this.pending);
  }

  /** The vendor-error cadence: every interval, inside the window. */
  private retryVendorError(chain: Chain, failure: Failure): void {
    if (chain.mode?.kind !== "vendor_error") {
      // A CHAIN THAT WAS WAITING ON AN ALLOWANCE and now fails some other way
      // starts the vendor-error window at this failure.
      chain.mode = { kind: "vendor_error", sinceMs: this.deps.nowMs() };
    }
    const now = this.deps.nowMs();
    const deadline = chain.mode.sinceMs + VENDOR_ERROR_RETRY_WINDOW_MS;
    if (now + VENDOR_ERROR_RETRY_INTERVAL_MS > deadline) {
      this.giveUp(
        chain,
        LOGGER.message("the vendor kept failing the turn for the whole retry window; agent-repl stopped retrying and the turn keeps its failure"),
        `the next retry would start past the ${String(VENDOR_ERROR_RETRY_WINDOW_MS)}ms window`,
        { retried_for_ms: now - chain.mode.sinceMs, window_ms: VENDOR_ERROR_RETRY_WINDOW_MS },
      );
      return;
    }
    LOGGER.info(
      { chain: chain.id, turn_id: failure.turnId ?? "", retries: chain.retries, delay_ms: VENDOR_ERROR_RETRY_INTERVAL_MS },
      "the vendor failed the turn's API call; agent-repl retries it after the interval",
    );
    this.arm(chain, VENDOR_ERROR_RETRY_INTERVAL_MS);
  }

  /**
   * The usage-limit schedule, read off the newest rate-limit event of each
   * window: the vendor's refusal names the window and its reset.
   */
  private readAllowance(chain: Chain, failure: Failure): void {
    const now = this.deps.nowMs();
    const exhausted = exhaustedWindow(this.deps.readLimits(), now);
    if (exhausted !== undefined) {
      chain.mode = { kind: "usage_limit", window: exhausted, untilMs: exhausted.resetsAtMs + USAGE_LIMIT_RETRY_TAIL_MS };
      LOGGER.info(
        {
          chain: chain.id,
          turn_id: failure.turnId ?? "",
          window: exhausted.window,
          vendor_window: exhausted.name,
          resets_at_ms: exhausted.resetsAtMs,
          delay_ms: exhausted.resetsAtMs - now,
        },
        "the usage allowance is exhausted; agent-repl retries the turn when the window resets",
      );
      this.arm(chain, exhausted.resetsAtMs - now);
      return;
    }
    // THE RESET HAS COME and the vendor still refuses: the tail's cadence.
    if (chain.mode?.kind === "usage_limit") {
      if (now + VENDOR_ERROR_RETRY_INTERVAL_MS > chain.mode.untilMs) {
        this.giveUp(
          chain,
          LOGGER.message("the vendor kept refusing the turn's usage after the window reset; agent-repl stopped retrying and the turn keeps its failure"),
          `the next retry would start past the ${String(USAGE_LIMIT_RETRY_TAIL_MS)}ms after the ${chain.mode.window.window} window reset`,
          { window: chain.mode.window.window, resets_at_ms: chain.mode.window.resetsAtMs },
        );
        return;
      }
      LOGGER.info(
        { chain: chain.id, turn_id: failure.turnId ?? "", window: chain.mode.window.window, delay_ms: VENDOR_ERROR_RETRY_INTERVAL_MS },
        "the usage window has reset but the vendor still refuses; agent-repl retries after the interval",
      );
      this.arm(chain, VENDOR_ERROR_RETRY_INTERVAL_MS);
      return;
    }
    const detail = "no window's newest rate-limit event refused a request and is still to reset";
    if (failure.retryable) {
      LOGGER.info({ chain: chain.id, detail }, "the usage-limit failure names no exhausted allowance; it is retried as a vendor error");
      this.retryVendorError(chain, failure);
      return;
    }
    this.end(chain, LOGGER.message("the usage-limit failure names no exhausted allowance to wait for; the turn is not retried"), { detail });
  }

  private arm(chain: Chain, delayMs: number): void {
    this.cancelTimer();
    this.handle = this.deps.scheduler.setTimeout(() => {
      this.handle = undefined;
      void this.retry(chain);
    }, delayMs);
    this.pending = { attempt: chain.retries + 1, atMs: this.deps.nowMs() + delayMs, status: chain.status };
    this.deps.state(this.pending);
  }

  private async retry(chain: Chain): Promise<RetryNowOutcome> {
    if (this.chain !== chain) return { kind: "nothing_scheduled" };
    this.latched = false;
    const attempt = chain.retries + 1;
    // THE ATTEMPT IS STATED HERE, where it is made: the footer's "retrying
    // now" is this statement, not its countdown reaching zero (owner ruling,
    // 2026-10-21).
    this.pending = { attempting: true, attempt, status: chain.status };
    this.deps.state(this.pending);
    let delivery: ShimPromptDelivery;
    try {
      delivery = await this.deps.deliver(vendorErrorRetryPrompt(attempt));
    } catch (err) {
      const cause = err instanceof Error ? err.message : String(err);
      if (this.chain !== chain) return { kind: "ended", detail: cause };
      const why = LOGGER.message("the vendor refused the retry prompt; agent-repl stopped retrying and the turn keeps its failure");
      this.abandon(chain, { why, cause, level: "error", fields: { attempt } }, () => this.giveUp(chain, why, cause, { attempt }));
      return { kind: "ended", detail: cause };
    }
    // A CHAIN ENDED WHILE THE DELIVERY WAS AWAITED (a prompt was submitted, the
    // shim stood down) is not revived by it.
    if (this.chain !== chain) {
      LOGGER.debug({ chain: chain.id, delivery: delivery.kind }, "the retry chain ended while its prompt was being delivered");
      return { kind: "ended", detail: "the retry chain ended while its prompt was being delivered" };
    }
    switch (delivery.kind) {
      case "delivered":
        chain.retries = attempt;
        chain.awaiting = delivery.turnId;
        this.unschedule();
        LOGGER.info(
          { chain: chain.id, attempt, turn_id: delivery.turnId, mode: chain.mode?.kind ?? "" },
          "delivered the retry; the main agent continues the failed turn",
        );
        return { kind: "retried" };
      case "busy":
        LOGGER.debug({ chain: chain.id, attempt, detail: delivery.detail }, "the main agent is busy; the retry asks again shortly");
        this.arm(chain, VENDOR_ERROR_RETRY_BUSY_MS);
        return { kind: "busy", detail: delivery.detail };
      case "unavailable":
        {
          const why = LOGGER.message("the session cannot take the retry prompt; the failed turn keeps its failure");
          this.abandon(chain, { why, cause: delivery.detail, level: "error", fields: { attempt, detail: delivery.detail } }, () =>
            this.end(chain, why, { attempt, detail: delivery.detail }),
          );
        }
        return { kind: "ended", detail: delivery.detail };
    }
  }

  /** The chain ran out: ERROR, because the turn's work is left undone. CAUSE says what ran out. */
  private giveUp(chain: Chain, why: LogMessage, cause: string, fields: Record<string, unknown>): void {
    this.closeChain(undefined);
    LOGGER.error({ chain: chain.id, retries: chain.retries, mode: chain.mode?.kind ?? "", cause, ...fields }, why);
  }

  /**
   * The chain ends before making the retry its failed turn's terminal
   * promised: ERROR, because the turn's work is left undone. The abandonment
   * is STATED, naming that turn, so the feed draws the failure it withheld.
   * A chain whose latest retry already ran made its promise good, and one
   * that promised nothing has nothing to take back: each ends as UNPROMISED
   * says. A stand-down records at INFO, as its end always did: standing down
   * is the shim's own act, and the failure it leaves is drawn.
   */
  private abandon(chain: Chain, ending: ChainAbandonment, unpromised: () => void): void {
    const { why, cause, level, fields } = ending;
    const promised = chain.awaiting === undefined ? chain.promisedTurn : undefined;
    if (promised === undefined) {
      unpromised();
      return;
    }
    this.closeChain({ abandoned: true, failedTurn: promised, cause });
    const abandoned = { chain: chain.id, retries: chain.retries, mode: chain.mode?.kind ?? "", failed_turn: promised, abandoned: true, ...fields };
    if (level === "error") LOGGER.error({ cause, ...abandoned }, why);
    else LOGGER.info({ cause, ...abandoned }, why);
  }

  private end(chain: Chain, why: LogMessage, fields: Record<string, unknown>): void {
    this.closeChain(undefined);
    LOGGER.info({ chain: chain.id, retries: chain.retries, mode: chain.mode?.kind ?? "", ...fields }, why);
  }

  /**
   * THE ONE WAY A CHAIN ENDS: its timer and latch are dropped, its last
   * statement made (ABANDONED, or that no retry is due), and its standing
   * withdrawn. Every ending (giving up, ending, abandoning) comes through
   * here, so none can leave a timer, a latch or a standing behind.
   */
  private closeChain(abandoned: AbandonedRetry | undefined): void {
    this.cancelTimer();
    this.latched = false;
    if (abandoned === undefined) {
      this.unschedule();
    } else {
      this.pending = abandoned;
      this.deps.state(abandoned);
    }
    this.chain = undefined;
    this.deps.standing(false);
  }

  private cancelTimer(): void {
    if (this.handle === undefined) return;
    this.deps.scheduler.clearTimeout(this.handle);
    this.handle = undefined;
  }

  /** State that no retry is due, once, when one was. */
  private unschedule(): void {
    if (this.pending === undefined) return;
    this.pending = undefined;
    this.deps.state(undefined);
  }

  /** What keeps this from being handed over now, or absence: a chain's next step is a timer of this process. */
  get uncarried(): string | undefined {
    return this.chain === undefined ? undefined : "a failed turn waits for its retry";
  }

  /** The state a detaching shim hands over (engine/carry.ts). */
  carry() {
    return { nextChainId: this.nextChainId };
  }

  /** Take over the state {@link carry} answered in the shim before this one. */
  adopt(carried: ReturnType<VendorErrorRetry["carry"]>): void {
    ({ nextChainId: this.nextChainId } = carried);
  }
}

/**
 * The `unmodeled` types waiting can cure: a failure that stated no status
 * (the connection itself failed), a timeout or conflict, and every 5xx. The
 * set the vendor's own retry made, so turning its retries off retries nothing
 * less.
 */
function retryableUnmodeled(type: string): boolean {
  return type === "unknown" || type === "http_408" || type === "http_409" || /^http_5\d\d$/.test(type);
}

/**
 * Whether a terminal is an API failure waiting can cure. A refusal of the
 * request itself (malformed, too large, unauthorized, unpaid, a model that
 * does not exist, too much output asked for) fails the same way however
 * often it is sent, so it is never retried.
 */
export function isRetryableApiFailure(frame: conversationv1.AgentFrame): boolean {
  if (frame.result.case !== "failure") return false;
  const failure = frame.result.value.failure;
  if (failure.case !== "apiRequestFailed") return false;
  const kind = failure.value.kind;
  switch (kind.case) {
    case "overloaded":
    case "internal":
    case "rateLimited":
    case "unreachable":
      return true;
    case "unmodeled":
      return retryableUnmodeled(kind.value.type);
    case "invalidRequest":
    case "authenticationFailed":
    case "permissionDenied":
    case "notFound":
    case "requestTooLarge":
    case "billingError":
    case "oauthOrgNotAllowed":
    case "maxOutputTokens":
      return false;
    case undefined:
      throw new Error("an api_request_failed terminal carries no kind");
  }
}

/** The failure a terminal ended on, in the vendor's words, for the schedule's line. */
function failureStatus(frame: conversationv1.AgentFrame): string {
  if (frame.result.case !== "failure") return "";
  const failure = frame.result.value;
  if (failure.failure.case === "apiRequestFailed") return failure.failure.value.message;
  return failure.errors[failure.errors.length - 1] ?? failure.failure.case ?? "";
}

/** Whether a terminal is an API request that never reached the API. */
function isUnreachable(frame: conversationv1.AgentFrame): boolean {
  if (frame.result.case !== "failure") return false;
  const failure = frame.result.value.failure;
  return failure.case === "apiRequestFailed" && failure.value.kind.case === "unreachable";
}

/**
 * Whether a terminal is a usage limit: the set the daemon's footer resolves
 * to `vendor_fault · usage_limit` (daemon resolve/footer/chips.go).
 */
function isUsageLimit(frame: conversationv1.AgentFrame): boolean {
  if (frame.result.case !== "failure") return false;
  const failure = frame.result.value.failure;
  switch (failure.case) {
    case "apiRequestFailed":
      return failure.value.kind.case === "rateLimited";
    case "blockingLimit":
    case "rapidRefillBreaker":
      return true;
    default:
      return false;
  }
}

/**
 * Stamps PROMISE onto a failed terminal (AgentFailure.retry_promised). A
 * promise for a terminal that is no failure is a defect of the caller, and
 * throws.
 */
export function stampRetryPromise(frame: conversationv1.AgentFrame, promise: RetryPromise): void {
  if (frame.result.case !== "failure") {
    throw new Error(`a retry was promised to a terminal that is no failure (${String(frame.result.case)})`);
  }
  frame.result.value.retryPromised = create(conversationv1.AgentFailureRetryPromisedSchema, { attempt: promise.attempt });
}

/** The schedule as the session stream states it: the next retry, the one waiting for the network, the one being made, an abandoned one, or none. */
export function vendorErrorRetryUpdate(stated: StatedRetry | undefined): conversationv1.SessionUpdate {
  return create(conversationv1.SessionUpdateSchema, {
    update: {
      case: "vendorErrorRetry",
      value: create(conversationv1.SessionVendorErrorRetrySchema, { stated: statedArm(stated) }),
    },
  });
}

/** The `SessionVendorErrorRetry.stated` arm for STATED; unset when none is pending. */
function statedArm(stated: StatedRetry | undefined): conversationv1.SessionVendorErrorRetry["stated"] {
  if (stated === undefined) return { case: undefined };
  if ("abandoned" in stated) {
    return {
      case: "abandoned",
      value: create(conversationv1.SessionVendorErrorRetryAbandonedSchema, {
        failedTurn: create(conversationv1.TurnIdSchema, { value: stated.failedTurn }),
        cause: stated.cause,
      }),
    };
  }
  if ("attempting" in stated) {
    return {
      case: "attempting",
      value: create(conversationv1.SessionVendorErrorRetryAttemptingSchema, { attempt: stated.attempt, status: stated.status }),
    };
  }
  if ("awaitingNetwork" in stated) {
    return {
      case: "awaitingNetwork",
      value: create(conversationv1.SessionVendorErrorRetryAwaitingNetworkSchema, { attempt: stated.attempt, status: stated.status }),
    };
  }
  return {
    case: "scheduled",
    value: create(conversationv1.SessionVendorErrorRetryScheduledSchema, {
      attempt: stated.attempt,
      nextAttemptAtMs: BigInt(stated.atMs),
      status: stated.status,
    }),
  };
}

/** shim.v1.RetryVendorErrorNow's answer for OUTCOME. */
export function retryVendorErrorNowResponse(outcome: RetryNowOutcome): shimv1.RetryVendorErrorNowResponse {
  const arm = ((): shimv1.RetryVendorErrorNowResponse["outcome"] => {
    switch (outcome.kind) {
      case "retried":
        return { case: "retried", value: create(shimv1.RetryVendorErrorNowRetriedSchema, {}) };
      case "nothing_scheduled":
        return { case: "nothingScheduled", value: create(shimv1.RetryVendorErrorNowNothingScheduledSchema, {}) };
      case "busy":
        return { case: "busy", value: create(shimv1.RetryVendorErrorNowBusySchema, { detail: outcome.detail }) };
      case "ended":
        return { case: "ended", value: create(shimv1.RetryVendorErrorNowEndedSchema, { detail: outcome.detail }) };
    }
  })();
  return create(shimv1.RetryVendorErrorNowResponseSchema, { outcome: arm });
}
