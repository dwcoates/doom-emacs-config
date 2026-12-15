/**
 * pageStreams — THE ONE CONNECTION THIS PAGE HOLDS.
 *
 * A BROWSER CANNOT HOLD MANY STANDING STREAMS AT ONCE, and that is not a
 * tuning question. The daemon serves h2c, but no browser negotiates cleartext
 * HTTP/2, so this page talks HTTP/1.1 — which caps it at about SIX connections
 * per host. A server-streaming Connect call pins one for its whole life, and
 * this webapp held six (`WatchWorkspaceRoster`, `WatchWebWorkspace`,
 * `WatchDaemon`, `WatchTopbar`, `WatchFooter`, and a held-prompt tray's own)
 * before its feed tail was even opened. The seventh did NOT fail: it QUEUED, forever, with
 * no request on the wire, no error and no card — so `WatchFeed` was never
 * issued and no row the workspace produced after the page loaded was ever
 * drawn. Reloading appeared to fix it only because a fresh `OpenFeed` page
 * happened to contain the rows. Every expanded subagent bubble opens another
 * feed tail, so the count grew with the conversation and no fixed budget could
 * have contained it.
 *
 * SO THE PAGE OPENS ONE STREAM AND NOTHING ELSE OPENS ANY. `WatchPage` is it;
 * `SubscribePage` and `UnsubscribePage` are unary and hold no connection
 * between calls. Exceeding the cap is not something a component can now get
 * wrong — there is no second stream in the protocol for it to open.
 *
 * A SUBSCRIPTION LOOKS EXACTLY LIKE THE STREAM IT REPLACES. `watch()` yields
 * the same `Watch*Response` the dedicated rpc yielded, so every caller is still
 * an ordinary `watchStream` with its own backoff, its own `daemon_unreachable`
 * window and its own reopen. Nothing about a component's stream contract
 * changed except which socket carries it.
 *
 * THE ATTACHMENT IS A LATCH AND IT ALWAYS SETTLES. `watch()` awaits the page's
 * attachment before subscribing, because the daemon refuses a subscription for
 * a page it has not registered. The promise RESOLVES on the daemon's `attached`
 * frame and REJECTS when the page's stream ends without one. The one attach
 * it does not resolve on is a daemon serving another webapp build: the page
 * subscribes nothing until its reload, which ends the stream and so rejects. A rejection reaches the caller's own `watchStream` as an ordinary
 * open failure, which files its card and retries on backoff, by which time the
 * page's stream has reopened and re-attached.
 *
 * EVERY PAGE CALL ECHOES THE ATTACHMENT. Two daemons run side by side at a
 * deploy's handover, the page's stream is in one of them, and a unary call is
 * a new connection either may accept. `PageAttached` hands the page a
 * `PageAttachment` naming the daemon that holds the stream; `SubscribePage`
 * and `UnsubscribePage` echo it, and the daemon that receives the call sends
 * it to the one the attachment names. When that daemon no longer holds the
 * page it answers `page_gone`, which is not a failure: the generation is over,
 * so the page detaches, reopens its stream, and the subscription is made
 * again under the next attachment (planned-reopen.ts).
 *
 * A DAEMON MOVE ENDS THE GENERATION AT ONCE (the web view host's
 * `setDaemon`, `StreamContext.onDaemonMoved`). Every subscription on the page
 * belongs to the daemon being left, so the page detaches synchronously inside
 * the move, before any reopen can run: a subscription reopened by the same
 * move waits on the NEXT generation's attachment, which only the daemon now
 * named can settle, and can never subscribe at a daemon the page holds no
 * stream on. The run the move ended then ends late, and its own end detaches
 * nothing, since the generation it opened for is already gone.
 *
 * A PLANNED ENDING ENDS EVERY SUBSCRIPTION AS PLANNED. The daemon ends a page
 * with `ending` when it stands down and when its successor takes the shared
 * address over (the handover's promotion), after each subscription's last
 * frame and with no `ended` frame for any of them. So each subscription's
 * stream is ended with a `PlannedReopen`, which reopens it under the next
 * attachment filing nothing; a bare close would read as a stream that
 * stopped on its own, which files `daemon_unreachable` at ERROR for every
 * subscription on every handover.
 *
 * A PAGE NOBODY SEES ATTACHES AGAIN AND ASKS FOR NOTHING ELSE. Once the
 * page's stream has ended, a page that is not seen (page-seen.ts) is DORMANT:
 * every subscription, feed open and attach listener waits (`awake`) until a
 * reader sees it. It keeps what it drew, and catches up when it is shown, by
 * its feed's resume. So a handover costs a page nobody is looking at one
 * attach, rather than an attach, seven subscriptions and a feed open.
 *
 * THE ATTACH ITSELF NEVER WAITS: the page's stream is how the daemon knows
 * the page's view stands (pageheld), and Emacs still holds the page and
 * reports it held. A dormant page that opened no stream was counted by the
 * daemon as held by Emacs with no page view standing, after every handover,
 * until a reader saw it (2026-12-15 13:47:51, `daemon.pageheld.views`
 * cause=emacs_only).
 */
import type { MessageInitShape } from "@bufbuild/protobuf";
import { ConnectError } from "@connectrpc/connect";
import { PlannedReopen } from "./planned-reopen.js";
// CONNECT'S OWN PARSER, not a second copy of its table. `PageSubscriptionFailed`
// carries the code as connect-go spells it, and this is the function connect
// itself parses that spelling with; duplicating the mapping here would be two
// contracts for one wire. It is marked internal by the package, so the version
// is pinned and an unparseable code is refused rather than defaulted (below).
import { codeFromString } from "@connectrpc/connect/protocol-connect";
import { createListeners } from "../listeners.js";
import { createLogger } from "../log.js";
import type { PageSeen } from "../page-seen.js";
import { SUCCESSOR_HEADER } from "./moved.js";
import { WITHHELD_HEADER } from "./withheld.js";
import {
  SubscribePageRequestSchema,
  SubscribePageResponseSchema,
  WatchPageResponseSchema,
  type WatchPageRequestSchema,
  type PageAttachment,
  type PageFrame,
  type SubscribePageRequest,
  type WatchPageResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_page_pb.js";
import { reportClientFailure } from "./link.js";
import { MalformedView } from "./malformed.js";
import { watchStream, type StreamContext, type StreamHandle } from "./streams.js";
import { callUnary } from "./unary.js";

const log = createLogger("webapp.rpc.page-streams");

/** The slice of the context this module needs; the whole AppContext fits. */
export interface PageStreamContext extends StreamContext {
  /** Whether the page has gone quiet (the workspace moved to a successor). */
  isQuiesced(): boolean;
  /** Whether an in-place adoption is being answered now (context.ts); `callUnary` reads it. */
  isAdopting(): boolean;
  /** The webapp build this page runs, compared with the one its attach states. */
  readonly webappBuild: string;
}

/** The `SubscribePageRequest.request` arms, which are also the `PageFrame` arms. */
export type PageWatchKind = NonNullable<SubscribePageRequest["request"]["case"]>;

/**
 * The `request` oneof as a CALLER writes it: the init shape, so a component
 * passes the same plain object literal it passed the dedicated rpc.
 */
type SubscribeRequestInit = NonNullable<
  MessageInitShape<typeof SubscribePageRequestSchema>["request"]
>;

/** The request one arm takes. */
export type PageWatchRequest<K extends PageWatchKind> = Extract<
  SubscribeRequestInit,
  { case: K }
>["value"];

/** The response one arm pushes. */
export type PageWatchResponse<K extends PageWatchKind> = NonNullable<
  Extract<PageFrame["payload"], { case: K }>["value"]
>;

export interface PageStreams {
  /**
   * Open one subscription on the page's stream.
   *
   * The iterable ends when the subscription ends — the daemon finished it, the
   * page's own stream died, or SIGNAL aborted — which is exactly the ending
   * `watchStream` already knows how to read.
   */
  watch<K extends PageWatchKind>(
    kind: K,
    request: PageWatchRequest<K>,
    signal: AbortSignal,
  ): AsyncIterable<PageWatchResponse<K>>;
  /** The id this document minted for itself; it rides every page-mux record. */
  readonly page: string;
  /**
   * Tell FN every time the page's stream attaches to a daemon: the first
   * attach and every re-attach after the stream was lost (a daemon restart, a
   * handover). A DORMANT page's attach is told once a reader sees it.
   * Answers the unsubscribe.
   */
  onAttached(fn: () => void): () => void;
  /**
   * Resolve once the page may talk to the daemon: at once unless the page is
   * DORMANT (its stream ended while no reader saw it), and otherwise when a
   * reader first sees it, or when SIGNAL aborts. Every call a page makes on
   * its own initiative after its stream ended (a feed's reopen, every
   * subscription) waits here, so a page nobody sees asks the daemon nothing
   * but its stream's attach.
   */
  awake(signal: AbortSignal): Promise<void>;
}

/** What a page's stream states of itself and reads its readers' sight from. */
export interface PageStreamsOptions {
  /** Which document this is (WatchPageRequest.document); unset for none. */
  document?: PageDocumentInit;
  /**
   * Whether a reader can see the page now. Unset for a document a reader
   * always sees (the web view host), which reattaches at once.
   */
  seen?: PageSeen;
}

export interface PageStreamsHandle extends PageStreams {
  /** Cancel the page's own stream. Idempotent. */
  cancel(): void;
}

/** What a subscription's open throws when the page's stream is not up. */
export class PageDetached extends Error {
  constructor(page: string) {
    super(`the page ${page} holds no stream on this daemon`);
    this.name = "PageDetached";
  }
}

/**
 * A subscription's inbox: pushes in, one at a time, until it closes.
 *
 * It is UNBOUNDED on purpose. The daemon's writer blocks until this page's
 * socket takes a frame, so the only thing that can pile up here is what the
 * socket has already delivered and a consumer has not yet drawn — and dropping
 * one of those would lose a row nothing would ever resend.
 */
class FrameQueue<T> {
  private readonly waiting: T[] = [];
  private wake: (() => void) | null = null;
  private closed = false;
  /** The error this subscription ended IN, thrown after the backlog drains. */
  private failure: { cause: unknown } | null = null;

  push(value: T): void {
    if (this.closed) return;
    this.waiting.push(value);
    this.wake?.();
  }

  close(): void {
    if (this.closed) return;
    this.closed = true;
    this.wake?.();
  }

  /**
   * End this subscription IN FAILURE.
   *
   * The frames already delivered are still drawn — they were true when they
   * were sent, and dropping them would lose rows nothing will resend — and the
   * error is thrown once the backlog is empty, so the caller's own
   * `watchStream` reads it as the open failure it is.
   */
  fail(cause: unknown): void {
    if (this.closed) return;
    this.failure = { cause };
    this.close();
  }

  async *drain(): AsyncGenerator<T> {
    for (;;) {
      while (this.waiting.length > 0) {
        yield this.waiting.shift() as T;
      }
      if (this.closed) {
        if (this.failure !== null) throw this.failure.cause;
        return;
      }
      await new Promise<void>((resolve) => {
        this.wake = () => {
          this.wake = null;
          resolve();
        };
      });
    }
  }
}

/** One generation of the page's stream, and whether it is registered yet. */
interface Attachment {
  /** Resolves once the daemon has registered the page; rejects when it will not. */
  readonly ready: Promise<void>;
  /** The attachment the daemon issued, set before `ready` resolves and echoed on every page call. */
  issued: PageAttachment | undefined;
  resolve(): void;
  reject(cause: unknown): void;
  settled: boolean;
}

function newAttachment(): Attachment {
  let resolveFn: () => void = () => undefined;
  let rejectFn: (cause: unknown) => void = () => undefined;
  const ready = new Promise<void>((resolve, reject) => {
    resolveFn = resolve;
    rejectFn = reject;
  });
  // A rejection nobody is awaiting YET must not surface as an unhandled
  // rejection: the whole point of this promise is that it may be awaited later.
  void ready.catch(() => undefined);
  const attachment: Attachment = {
    ready,
    issued: undefined,
    settled: false,
    resolve(): void {
      if (attachment.settled) return;
      attachment.settled = true;
      resolveFn();
    },
    reject(cause: unknown): void {
      if (attachment.settled) return;
      attachment.settled = true;
      rejectFn(cause);
    },
  };
  return attachment;
}

/**
 * Which document opens the page's stream (agentrepl.v1
 * WatchPageRequest.document): one of Emacs's own web views, stating the
 * webapp build it was loaded from and the host's reload generation, or one
 * workspace's page, naming its workspace, which the daemon counts as a page
 * view Emacs holds.
 */
export type PageDocumentInit = NonNullable<MessageInitShape<typeof WatchPageRequestSchema>["document"]>;

/**
 * Open this page's one stream and answer the handle every component subscribes
 * through. PAGE is the id this document minted for itself; DOCUMENT is what it
 * states of itself (PageDocumentInit).
 */
export function startPageStreams(ctx: PageStreamContext, page: string, options: PageStreamsOptions = {}): PageStreamsHandle {
  const { document, seen } = options;
  const subscriptions = new Map<string, FrameQueue<PageFrame>>();
  const attachedListeners = createListeners();
  const wakeListeners = createListeners();
  let attachment = newAttachment();
  /** The generation the page's current run was opened for; its end detaches only that one. */
  let runAttachment = attachment;
  let nextId = 0;
  /** Whether the current run read the daemon's planned ending. Reset per run. */
  let endingRead = false;
  /** Whether the page's stream has ended once, after which it reattaches behind the in-place adoption. */
  let endedOnce = false;
  /** Whether the page's stream ended while no reader saw it, until one does. */
  let dormant = false;
  /** Whether the page's stream is attached now: its attach listeners are owed a call once it wakes. */
  let attachedNow = false;
  /** Whether the handle was cancelled: a subscription an `awake` released for it opens nothing. */
  let cancelled = false;
  const unsubscribeFromSeen =
    seen?.onChange((isSeen) => {
      if (!isSeen || !dormant) return;
      dormant = false;
      log.info("a reader sees the page; it subscribes again and catches up", {
        operation: "rpc.page-woken",
        context: { page, attached: attachedNow },
      });
      wakeListeners.notify();
      // THE ATTACH A DORMANT PAGE MADE TOLD NO LISTENER, so the wake does.
      if (attachedNow) attachedListeners.notify();
    }) ?? ((): void => undefined);

  // THE PAGE'S OWN STREAM IS AN ORDINARY STANDING STREAM, so it gets the
  // ordinary machinery: an ending it did not ask for is a transport failure,
  // reported once and reopened on backoff. Every subscription on it ends when
  // it does, and each of those callers reopens on its own backoff — finding a
  // re-attached page by the time it does.
  const stream: StreamHandle = watchStream<WatchPageResponse>(ctx, {
    name: "WatchPage",
    schema: WatchPageResponseSchema,
    open: (client, signal) => openRun(client, signal),
    // THE DAEMON'S PLANNED EXIT ENDS THE PAGE WITH `ending`, after every
    // subscription on it has sent its own last frame: the page reopens on the
    // daemon that serves next without filing the unreachable failure.
    plannedEnding: (response) => {
      if (response.frame.case !== "ending") return false;
      endingRead = true;
      return true;
    },
    onPush: (response) => routeFrame(response),
    onEnd: (end) => {
      endedOnce = true;
      // DORMANT FIRST, so a subscription reopening from the end below already
      // finds the page asleep.
      if (end.kind !== "cancelled" && seen !== undefined && !seen.isSeen()) {
        dormant = true;
        log.info("the page's stream ended while no reader sees it; it attaches again and subscribes nothing until one does", {
          operation: "rpc.page-dormant",
          context: { page, planned: endingRead },
        });
      }
      // A run a daemon move ended has had its generation detached already
      // (below); detaching again would end the generation the move began.
      if (runAttachment === attachment) detach(endingRead);
    },
  });
  // SUBSCRIBED AFTER THE STREAM, and it does not matter: the detach is
  // synchronous and every stream's reopen after the move is not, so no
  // subscription reads a generation the move has ended.
  const unsubscribeFromMove = ctx.onDaemonMoved(() => {
    log.info("the page's daemon moved; every subscription on it ends and reopens there", {
      operation: "rpc.page-daemon-moved",
      context: { page, subscriptions: subscriptions.size },
    });
    detach(false);
  });

  return {
    page,
    watch,
    awake,
    onAttached(fn: () => void): () => void {
      return attachedListeners.add(fn);
    },
    cancel(): void {
      cancelled = true;
      unsubscribeFromMove();
      unsubscribeFromSeen();
      stream.cancel();
      detach(false);
      wakeListeners.notify();
    },
  };

  /**
   * One run of the page's stream. Every run after the stream first ended
   * waits behind the page's in-place adoption (context.ts), so the page does
   * not attach to a successor still holding that adoption. It never waits for
   * a reader: the daemon counts the page's view by this stream.
   */
  async function* openRun(client: PageStreamContext["client"], signal: AbortSignal): AsyncGenerator<WatchPageResponse> {
    if (endedOnce) await ctx.awaitAdopted(signal, "WatchPage");
    if (signal.aborted) return;
    endingRead = false;
    runAttachment = attachment;
    yield* client.watchPage(document === undefined ? { page } : { page, document }, { signal });
  }

  function awake(signal: AbortSignal): Promise<void> {
    if (!dormant || signal.aborted) return Promise.resolve();
    return new Promise<void>((resolve) => {
      const done = (): void => {
        unsubscribe();
        signal.removeEventListener("abort", done);
        resolve();
      };
      const unsubscribe = wakeListeners.add(done);
      signal.addEventListener("abort", done, { once: true });
    });
  }

  /** Draw one frame off the page's stream onto the subscription it addresses. */
  function routeFrame(response: WatchPageResponse): void {
    const frame = response.frame;
    switch (frame.case) {
      case "attached":
        // A DAEMON OF ANOTHER WEBAPP BUILD is one this page subscribes
        // nothing from: its frames carry fields this build has no descriptor
        // for. The page waits, attached but unsubscribed, for the reload the
        // deploy pushes it onto the daemon's build.
        if (frame.value.webappBuild !== ctx.webappBuild) {
          log.info("the daemon serves another webapp build; this page subscribes nothing until it is reloaded onto it", {
            operation: "rpc.page-stale-build",
            context: { page, running: ctx.webappBuild, served: frame.value.webappBuild },
          });
          return;
        }
        // A DAEMON OF THIS BUILD ALWAYS ISSUES ONE. Its absence is a malformed
        // frame, and the page subscribes nothing on an attachment it cannot
        // name.
        if (frame.value.attachment === undefined || frame.value.attachment.instance === "") {
          throw new MalformedView("PageAttached.attachment", "the daemon attached the page and issued no attachment");
        }
        log.info("the page's one standing stream is attached", {
          operation: "rpc.page-attached",
          context: { page, instance: frame.value.attachment.instance, sequence: String(frame.value.attachment.sequence) },
        });
        attachment.issued = frame.value.attachment;
        attachment.resolve();
        attachedNow = true;
        // A DORMANT PAGE ASKS NOTHING OF THE DAEMON: its listeners are told
        // once a reader sees it (the wake, above).
        if (!dormant) attachedListeners.notify();
        return;
      case "push": {
        const queue = subscriptions.get(frame.value.subscription);
        if (queue === undefined) {
          // A push for a subscription this page has already dropped. It is the
          // ordinary race between `UnsubscribePage` and the frames already on
          // the wire, not a fault: the daemon stops on its own.
          log.debug("a push arrived for a subscription this page had already ended", {
            operation: "rpc.page-push-unclaimed",
            context: { page, subscription: frame.value.subscription },
          });
          return;
        }
        queue.push(frame.value);
        return;
      }
      case "ended": {
        const ended = frame.value;
        const queue = subscriptions.get(ended.subscription);
        if (queue === undefined) {
          // THE ENDING OF A SUBSCRIPTION THIS PAGE HAS ALREADY DROPPED, which
          // is the ordinary shape of the client's own `UnsubscribePage`: the
          // id leaves this map BEFORE the verb is sent, so its `unsubscribed`
          // frame always lands here. Nothing is drawn and nothing above debug
          // is said, because nothing happened that a reader did not ask for.
          log.debug("an ending arrived for a subscription this page had already dropped", {
            operation: "rpc.page-ended-unclaimed",
            context: { page, subscription: ended.subscription, how: String(ended.how.case) },
          });
          return;
        }
        switch (ended.how.case) {
          case "unsubscribed":
            // This page asked for it. It reaches a queue only when the ending
            // raced the drop, and it is still the end this page wanted.
            log.debug("a page subscription ended at this page's own request", {
              operation: "rpc.page-subscription-unsubscribed",
              context: { page, subscription: ended.subscription },
            });
            queue.close();
            return;
          case "sourceEnded":
            // NOTHING FAILED; there is simply nothing further to push. The
            // subscription's iterable ends without an error, which is exactly
            // what a dedicated `Watch*` stream concluding cleanly gave its
            // caller — and what the caller does with that is unchanged.
            log.info("a page subscription's source finished", {
              operation: "rpc.page-subscription-source-ended",
              context: { page, subscription: ended.subscription },
            });
            // THE COMPONENT IS NOW PERMANENTLY UNFED and nothing else says so:
            // the queue closes, the caller's stream concludes, and its surface
            // stands with whatever it last drew (the audit's N2 row 8). The
            // footer carries the notice.
            reportClientFailure(
              "subscription_source_ended",
              `the ${ended.subscription} page subscription ended (source_ended)`,
            );
            queue.close();
            return;
          case "failed": {
            // THE DEDICATED RPC'S OWN ERROR, CARRIED AS DATA. A multiplexed
            // subscription has no status of its own to fail with — the page's
            // stream is healthy and must stay open for its other
            // subscriptions — so the code and message are rebuilt into the
            // ConnectError the caller's `watchStream` would have caught from
            // its own stream, and it draws the same card off the same code.
            // AN UNREADABLE CODE IS A MALFORMED FRAME, NOT `Unknown`. Passing
            // the undefined straight to `ConnectError` would quietly mint
            // `Code.Unknown` and draw a plausible card for a daemon that
            // spelled its own contract wrong — the fallback this layer is not
            // allowed to have.
            const code = codeFromString(ended.how.value.code);
            if (code === undefined) {
              throw new MalformedView(
                "PageSubscriptionFailed.code",
                `subscription ${ended.subscription} failed with ${JSON.stringify(ended.how.value.code)}, which is not a Connect code`,
              );
            }
            // A HANDOVER RIDES AS THE SAME METADATA a dedicated stream's
            // refusal carries, so the caller tells a move apart through the one
            // reader (moved.ts successorOf) and files no failure for it.
            const handedAway = ended.how.value.handedAway;
            // SO DOES A SUBSCRIPTION WITHHELD from a workspace that is not
            // visible (withheld.ts isWithheld): planned, and filed nowhere.
            const withheld = ended.how.value.withheld !== undefined;
            const metadata = new Headers();
            if (handedAway !== undefined) metadata.set(SUCCESSOR_HEADER, handedAway.address);
            if (withheld) metadata.set(WITHHELD_HEADER, "1");
            const failure = new ConnectError(ended.how.value.message, code, metadata);
            const planned = handedAway !== undefined || withheld;
            log.log(planned ? "info" : "error", log.message("a page subscription failed: {message}", { message: ended.how.value.message }), {
              operation: handedAway !== undefined
                ? "rpc.page-subscription-handed-away"
                : withheld ? "rpc.page-subscription-withheld" : "rpc.page-subscription-failed",
              context: {
                page,
                subscription: ended.subscription,
                code: ended.how.value.code,
                cause: ended.how.value.message,
                ...(handedAway === undefined ? {} : { address: handedAway.address }),
              },
            });
            queue.fail(failure);
            return;
          }
          case "moved":
            // THE DAEMON SERVING THE VIEW ENDED IT CLEANLY (it stood down, or
            // stopped serving the workspace). Nothing failed and the view is
            // still wanted: the caller's stream reopens at once and is served
            // by whichever daemon serves it now.
            log.info("a page subscription's serving daemon ended it; subscribing again", {
              operation: "rpc.page-subscription-moved",
              context: { page, subscription: ended.subscription },
            });
            queue.fail(new PlannedReopen("the daemon serving the view ended it"));
            return;
          default:
            throw new MalformedView(
              "PageSubscriptionEnded.how",
              `subscription ${ended.subscription} ended with no arm saying how`,
            );
        }
      }
      case "ending":
        // CONSUMED BY THE STREAM'S PLANNED-ENDING CHECK before it can be
        // routed, so reaching here is this module's own defect.
        throw new Error("page-streams: the page's planned ending reached routeFrame past its plannedEnding check");
      default:
        throw new MalformedView(
          "WatchPageResponse.frame",
          "the page's stream sent a frame with no arm set",
        );
    }
  }

  /**
   * The page's stream ended: every subscription on it ends with it, and the
   * next `watch()` waits on the NEXT generation's attachment rather than on a
   * promise that has already settled. PLANNED is a stream the daemon ended
   * with its `ending`: each subscription then reopens as planned.
   */
  function detach(planned: boolean): void {
    attachedNow = false;
    attachment.reject(new PageDetached(page));
    for (const [, queue] of subscriptions) {
      if (planned) queue.fail(new PlannedReopen("the page's daemon ended its stream as planned"));
      else queue.close();
    }
    subscriptions.clear();
    attachment = newAttachment();
  }

  async function* watch<K extends PageWatchKind>(
    kind: K,
    request: PageWatchRequest<K>,
    signal: AbortSignal,
  ): AsyncGenerator<PageWatchResponse<K>> {
    // A DORMANT PAGE SUBSCRIBES NOTHING, though its stream attaches: the
    // subscription waits for a reader to see the page.
    await awake(signal);
    if (signal.aborted) return;
    if (cancelled) throw new PageDetached(page);
    // The generation this subscription belongs to, read BEFORE the await so a
    // detach during it cannot leave this subscription believing it joined a
    // stream it never did.
    const generation = attachment;
    await generation.ready;
    if (signal.aborted) return;
    const issued = generation.issued;
    if (issued === undefined) {
      throw new Error("page-streams: an attachment resolved with nothing issued");
    }

    const id = `${kind}-${++nextId}`;
    const queue = new FrameQueue<PageFrame>();
    subscriptions.set(id, queue);
    const stopOnAbort = (): void => queue.close();
    signal.addEventListener("abort", stopOnAbort, { once: true });
    try {
      const answer = await callUnary(
        ctx,
        "SubscribePage",
        (client, send) =>
          client.subscribePage(
            {
              page,
              attachment: issued,
              subscription: id,
              // The arm and its value are correlated by K, which the compiler
              // cannot carry through a generic construction of the oneof.
              request: { case: kind, value: request } as SubscribeRequestInit,
            },
            send,
          ),
        SubscribePageResponseSchema,
        { signal },
      );
      const outcome = answer.result.case === "success" ? answer.result.value.outcome.case : undefined;
      if (outcome === "pageGone") {
        // THE ATTACHMENT THIS CALL ECHOED IS OVER. When it is still the
        // page's current one, the page's stream is ending and has not said
        // so yet: the generation ends here and the stream reopens, so the
        // subscription made again waits on the next attachment rather than
        // echoing this one a second time.
        log.info("the page's attachment is over; the subscription is made again under the next one", {
          operation: "rpc.page-gone",
          context: { page, subscription: id, kind, current: generation === attachment },
        });
        if (generation === attachment) {
          detach(true);
          stream.reopen();
        }
        throw new PlannedReopen("the page's attachment is over");
      }
      if (outcome !== "subscribed") {
        throw new MalformedView("SubscribePageResponse.result", "the answer names no outcome");
      }
      for await (const frame of queue.drain()) {
        if (signal.aborted) return;
        yield payloadOf(kind, frame);
      }
    } finally {
      signal.removeEventListener("abort", stopOnAbort);
      subscriptions.delete(id);
      // TELL THE DAEMON ONLY WHILE THERE IS A PAGE TO TELL. A detached page's
      // subscriptions are already gone daemon-side with the stream that owned
      // them, so the unary would be work nobody has to do.
      if (generation === attachment) void unsubscribe(id, issued);
    }
  }

  /** End one subscription daemon-side, under the attachment ISSUED it was made under. */
  async function unsubscribe(id: string, issued: PageAttachment): Promise<void> {
    try {
      await ctx.client.unsubscribePage({ page, subscription: id, attachment: issued });
    } catch (err) {
      // The page is going away, or already has. It is RECORDED and not
      // reported: the daemon drops every subscription a departed page held, so
      // there is nothing here for a user to see or for this page to fix.
      log.debug("a page subscription could not be ended on the daemon", {
        operation: "rpc.page-unsubscribe-failed",
        context: { page, subscription: id, cause: String(err) },
      });
      // Debug-only was the whole of it before (the audit's N2 row 9). The
      // daemon may well have dropped the subscription with the page, but this
      // end could not confirm it, and an unconfirmed call is a link this page
      // cannot vouch for.
      reportClientFailure("unsubscribe_failed", `UnsubscribePage ${id} could not be delivered`);
    }
  }
}

/**
 * Read one frame's payload as the arm its subscription asked for.
 *
 * A MISMATCH IS ONE UNREADABLE FRAME, not a broken link: the daemon addressed
 * this subscription with a payload of another kind, which the caller's own
 * `watchStream` skips and files while the stream keeps running.
 */
function payloadOf<K extends PageWatchKind>(kind: K, frame: PageFrame): PageWatchResponse<K> {
  if (frame.payload.case !== kind || frame.payload.value === undefined) {
    throw new MalformedView(
      "PageFrame.payload",
      `subscription ${frame.subscription} asked for ${kind} and was sent ${String(frame.payload.case)}`,
    );
  }
  return frame.payload.value as PageWatchResponse<K>;
}
