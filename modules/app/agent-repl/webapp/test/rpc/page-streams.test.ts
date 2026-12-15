/**
 * The page's ONE standing stream.
 *
 * THE FIRST TEST HERE IS THE ONE THAT MATTERS. `a booted page opens exactly one
 * standing stream` counts the server-streaming calls a whole page makes, and it
 * FAILS on the code this module replaced: that page opened seven — six panel
 * watches plus the feed tail — against a browser cap of about six, so the
 * seventh queued forever with no request on the wire and the root feed never
 * received a live row. jsdom has no such cap, which is exactly why the count
 * has to be asserted rather than the symptom.
 */
import { successorOf } from "../../src/rpc/moved.js";
import { isWithheld } from "../../src/rpc/withheld.js";
import { fakePageSeen, type FakePageSeen } from "../page-seen-fake.js";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { create } from "@bufbuild/protobuf";
import { Code, ConnectError, createRouterTransport } from "@connectrpc/connect";
import { AgentRepl } from "../../../proto/gen/ts/agentrepl/v1/service_pb";
import type { MessageInitShape } from "@bufbuild/protobuf";
import {
  PageAttachedSchema,
  PageSubscriptionEndedSchema,
  WatchPageResponseSchema,
  type SubscribePageRequest,
  type UnsubscribePageRequest,
  type WatchPageRequest,
  type WatchPageResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_page_pb";
import { DaemonStreamEndingSchema } from "../../../proto/gen/ts/agentrepl/v1/daemon_stream_ending_pb";
import { WatchFooterResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_footer_pb";
import { WatchTopbarResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_topbar_pb";
import { FooterViewSchema } from "../../../proto/gen/ts/frontend/v1/footer_pb";
import { TopbarViewSchema } from "../../../proto/gen/ts/frontend/v1/topbar_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import type { FailureKind } from "../../../proto/gen/ts/frontend/v1/failure_pb";
import type { FailureSink } from "../../src/failure/sink.js";
import { createTicker } from "../../src/clock.js";
import { createAgentReplClient } from "../../src/rpc/client.js";
import { createAppContext, type AppContext } from "../../src/rpc/context.js";
import {
  clearClientFailures,
  standingClientFailure,
} from "../../src/rpc/link.js";
import { startPageStreams, type PageStreamsHandle } from "../../src/rpc/page-streams.js";
import { createDaemonOrigin, type DaemonOrigin } from "../../src/rpc/daemon-origin.js";
import { watchStream } from "../../src/rpc/streams.js";
import { captureLogRecords, forwardedRecords } from "../log-capture.js";

const WORKSPACE = create(WorkspaceRefSchema, { id: "ws-1", dir: "/w" });

beforeEach(() => {
  vi.useFakeTimers();
});
afterEach(() => {
  vi.useRealTimers();
});

/** Records every failure arm a page files. */
class RecordingSink implements FailureSink {
  readonly reported: string[] = [];
  report(kind: FailureKind): void {
    this.reported.push(kind.kind.case ?? "unset");
  }
  retract(): void {}
}

/** Let the router transport's zero-delay frames land. */
async function settle(): Promise<void> {
  for (let i = 0; i < 20; i += 1) await vi.advanceTimersByTimeAsync(0);
}

/** The page stream's planned ending frame. */
function pageEnding(): WatchPageResponse {
  return create(WatchPageResponseSchema, {
    frame: { case: "ending", value: create(DaemonStreamEndingSchema, {}) },
  });
}

/** A frame carrying the attachment latch. */
/** The attach frame, issuing attachment SEQUENCE of the scripted daemon. */
function attached(sequence = 1n): WatchPageResponse {
  return create(WatchPageResponseSchema, {
    frame: {
      case: "attached",
      value: create(PageAttachedSchema, {
        webappBuild: "test-webapp-build",
        attachment: { instance: "daemon-a", sequence },
      }),
    },
  });
}

/** The answer of a subscription that exists. */
const SUBSCRIBED = { result: { case: "success" as const, value: { outcome: { case: "subscribed" as const, value: {} } } } };
/** The answer of a subscribe whose attachment is over. */
const PAGE_GONE = { result: { case: "success" as const, value: { outcome: { case: "pageGone" as const, value: {} } } } };

/** A frame carrying one footer push addressed to SUBSCRIPTION. */
function footerPush(subscription: string, mark: bigint): WatchPageResponse {
  return create(WatchPageResponseSchema, {
    frame: {
      case: "push",
      value: {
        subscription,
        payload: {
          case: "footer",
          value: create(WatchFooterResponseSchema, {
            footer: create(FooterViewSchema, { strip: { clock: { turnStartedAtMs: mark } } }),
          }),
        },
      },
    },
  });
}

/** A frame carrying one topbar push addressed to SUBSCRIPTION. */
function topbarPush(subscription: string, title: string): WatchPageResponse {
  return create(WatchPageResponseSchema, {
    frame: {
      case: "push",
      value: {
        subscription,
        payload: {
          case: "topbar",
          value: create(WatchTopbarResponseSchema, {
            topbar: create(TopbarViewSchema, { title: { text: title } }),
          }),
        },
      },
    },
  });
}

/** A frame carrying a FOOTER payload addressed to SUBSCRIPTION. */
function misaddressedPush(subscription: string): WatchPageResponse {
  return footerPush(subscription, 7n);
}

/** A frame saying one subscription is over, and HOW. */
function ended(
  subscription: string,
  how: MessageInitShape<typeof PageSubscriptionEndedSchema>["how"] = {
    case: "sourceEnded",
    value: {},
  },
): WatchPageResponse {
  return create(WatchPageResponseSchema, {
    frame: {
      case: "ended",
      value: create(PageSubscriptionEndedSchema, { subscription, how }),
    },
  });
}

/** What one scripted daemon recorded and can be told to say next. */
interface FakeDaemon {
  /** Every server-streaming call the page opened, by rpc name. */
  readonly streamOpens: string[];
  /** Every WatchPage request the page opened its stream with. */
  readonly pageRequests: WatchPageRequest[];
  /** Every SubscribePage the page issued. */
  readonly subscribes: SubscribePageRequest[];
  /** Every UnsubscribePage the page issued. */
  readonly unsubscribes: UnsubscribePageRequest[];
  /** Push one frame down the page's stream. */
  send(frame: WatchPageResponse): void;
  /** End the page's stream, as a dropped link would. */
  endPageStream(): void;
  /** Refuse the next SubscribePage with this error. */
  refuseSubscribeWith(err: ConnectError | null): void;
  /** Refuse every UnsubscribePage with this error. */
  refuseUnsubscribeWith(err: ConnectError | null): void;
  /** Answer the next SubscribePage `page_gone`. */
  answerNextSubscribePageGone(): void;
  /** Answer the next SubscribePage with no outcome set. */
  answerNextSubscribeEmpty(): void;
  /** Hold the next SubscribePage unanswered until its caller cancels it. */
  holdNextSubscribe(): void;
}

/**
 * A daemon that serves the page mux and nothing else.
 *
 * It records which STREAMING rpcs were opened, which is the count the first
 * test asserts: a page that reached for a dedicated `Watch*` stream would
 * appear here as a second name.
 */
function fakeDaemon(): { client: ReturnType<typeof createAgentReplClient>; daemon: FakeDaemon } {
  const streamOpens: string[] = [];
  const pageRequests: WatchPageRequest[] = [];
  const subscribes: SubscribePageRequest[] = [];
  const unsubscribes: UnsubscribePageRequest[] = [];
  let outbound: WatchPageResponse[] = [];
  let wake: (() => void) | null = null;
  let open = true;
  let refusal: ConnectError | null = null;
  let unsubscribeRefusal: ConnectError | null = null;
  let goneNext = false;
  let emptyNext = false;
  let holdNext = false;

  const state: FakeDaemon = {
    streamOpens,
    pageRequests,
    subscribes,
    unsubscribes,
    send(frame: WatchPageResponse): void {
      outbound.push(frame);
      wake?.();
    },
    endPageStream(): void {
      open = false;
      wake?.();
    },
    refuseSubscribeWith(err: ConnectError | null): void {
      refusal = err;
    },
    refuseUnsubscribeWith(err: ConnectError | null): void {
      unsubscribeRefusal = err;
    },
    answerNextSubscribePageGone(): void {
      goneNext = true;
    },
    answerNextSubscribeEmpty(): void {
      emptyNext = true;
    },
    holdNextSubscribe(): void {
      holdNext = true;
    },
  };

  const transport = createRouterTransport(({ service }) => {
    service(AgentRepl, {
      watchPage: async function* (req) {
        streamOpens.push("WatchPage");
        pageRequests.push(req);
        open = true;
        outbound = [];
        for (;;) {
          while (outbound.length > 0) yield outbound.shift() as WatchPageResponse;
          if (!open) return;
          await new Promise<void>((resolve) => {
            wake = () => {
              wake = null;
              resolve();
            };
          });
        }
      },
      subscribePage: async (req, context) => {
        if (refusal !== null) throw refusal;
        subscribes.push(req);
        if (holdNext) {
          holdNext = false;
          await new Promise<void>((resolve) => context.signal.addEventListener("abort", () => resolve(), { once: true }));
        }
        if (goneNext) {
          goneNext = false;
          return PAGE_GONE;
        }
        if (emptyNext) {
          emptyNext = false;
          return { result: { case: "success" as const, value: {} } };
        }
        return SUBSCRIBED;
      },
      unsubscribePage: (req) => {
        unsubscribes.push(req);
        if (unsubscribeRefusal !== null) throw unsubscribeRefusal;
        return {};
      },
      // The dedicated streams a page must NOT open any more. Each records its
      // own name, so the count test names the offender rather than a number.
      watchFooter: async function* () {
        streamOpens.push("WatchFooter");
        await new Promise<void>(() => {});
      },
      watchTopbar: async function* () {
        streamOpens.push("WatchTopbar");
        await new Promise<void>(() => {});
      },
      watchWorkspaceRoster: async function* () {
        streamOpens.push("WatchWorkspaceRoster");
        await new Promise<void>(() => {});
      },
      watchDaemon: async function* () {
        streamOpens.push("WatchDaemon");
        await new Promise<void>(() => {});
      },
      watchWebWorkspace: async function* () {
        streamOpens.push("WatchWebWorkspace");
        await new Promise<void>(() => {});
      },
      watchFeed: async function* () {
        streamOpens.push("WatchFeed");
        await new Promise<void>(() => {});
      },
    });
  });
  return { client: createAgentReplClient(transport), daemon: state };
}

/** A context whose page stream runs against DAEMON. */
function contextFor(
  client: ReturnType<typeof createAgentReplClient>,
  failures: FailureSink,
  seen: FakePageSeen = fakePageSeen(),
  editor?: string,
): AppContext {
  return createAppContext({
    webappBuild: "test-webapp-build",
    client,
    workspace: WORKSPACE,
    editor,
    ticker: createTicker(1000),
    failures,
    seen,
    composerEnabled: false,
    page: "page-1",
  });
}

describe("the page's attach listeners", () => {
  it("tells a listener when the page's stream attaches", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    let told = 0;
    ctx.streams.onAttached(() => {
      told += 1;
    });
    await settle();

    // Act.
    daemon.send(attached());
    await settle();

    // Assert.
    expect(told).toBe(1);
    ctx.quiesce();
  });

  it("tells no listener when the daemon serves another webapp build", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    let told = 0;
    ctx.streams.onAttached(() => {
      told += 1;
    });
    await settle();

    // Act: the daemon states a build this page does not run.
    daemon.send(
      create(WatchPageResponseSchema, {
        frame: { case: "attached", value: create(PageAttachedSchema, { webappBuild: "another-build" }) },
      }),
    );
    await settle();

    // Assert: the page waits, unsubscribed, for its reload.
    expect(told).toBe(0);
    ctx.quiesce();
  });

  it("stops telling a listener that unsubscribed", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    let told = 0;
    const unsubscribe = ctx.streams.onAttached(() => {
      told += 1;
    });
    await settle();

    // Act.
    unsubscribe();
    daemon.send(attached());
    await settle();

    // Assert.
    expect(told).toBe(0);
    ctx.quiesce();
  });
});

describe("the page's one standing stream", () => {
  it("opens exactly one standing stream for every watch it holds", async () => {
    // Arrange: a page holding FIVE watches at once, every standing view the
    // webapp mounts beside its feed tail: five plus the tail is exactly the
    // count that exhausted the browser's per-host connection budget when each
    // took a connection of its own.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    // Act.
    const signals = [
      new AbortController(),
      new AbortController(),
      new AbortController(),
      new AbortController(),
      new AbortController(),
    ];
    const kinds = ["roster", "webWorkspace", "daemon", "topbar", "footer"] as const;
    for (const [index, kind] of kinds.entries()) {
      void (async () => {
        for await (const _ of ctx.streams.watch(kind, { workspace: WORKSPACE }, signals[index].signal)) {
          // Drained; this test asserts the connection count, not the pushes.
        }
      })();
    }
    await settle();

    // Assert: one stream, five subscriptions.
    expect(daemon.streamOpens).toEqual(["WatchPage"]);
    expect(daemon.subscribes).toHaveLength(5);
    for (const controller of signals) controller.abort();
    ctx.quiesce();
  });

  it("carries a subscription's pushes to the caller that asked for them", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    const seen: bigint[] = [];
    const controller = new AbortController();
    void (async () => {
      for await (const response of ctx.streams.watch(
        "footer",
        { workspace: WORKSPACE },
        controller.signal,
      )) {
        seen.push(response.footer?.strip?.clock?.turnStartedAtMs ?? 0n);
      }
    })();
    await settle();

    // Act.
    daemon.send(footerPush(daemon.subscribes[0].subscription, 42n));
    await settle();

    // Assert.
    expect(seen).toEqual([42n]);
    controller.abort();
    ctx.quiesce();
  });

  it("ends a subscription the daemon says is over", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    let over = false;
    const controller = new AbortController();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw; this test is about the ending.
      }
      over = true;
    })();
    await settle();

    // Act.
    daemon.send(ended(daemon.subscribes[0].subscription));
    await settle();

    // Assert.
    expect(over).toBe(true);
    ctx.quiesce();
  });

  it("ends every subscription when the page's own stream ends", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    let over = false;
    const controller = new AbortController();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
      over = true;
    })();
    await settle();

    // Act: the link drops.
    daemon.endPageStream();
    await settle();

    // Assert: a subscription cannot outlive the stream that carried it, or a
    // component would sit on a watch the daemon no longer holds.
    expect(over).toBe(true);
    ctx.quiesce();
  });

  it("refuses a subscription whose page stream dies before it attaches", async () => {
    // Arrange: a subscription opened while the page's stream is still being
    // accepted, so it is waiting on the attachment latch.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    const controller = new AbortController();
    // The outcome is captured BEFORE the stream is cut, because a rejection
    // with no handler yet attached is an unhandled rejection in this runtime —
    // and this test is about a rejection that happens while nothing is looking.
    const outcome = (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Never reached.
      }
      return null;
    })().then(
      () => null,
      (err: unknown) => err,
    );

    // Act: that stream dies without ever attaching.
    daemon.endPageStream();
    await settle();

    // Assert: the wait RESOLVES INTO A REFUSAL rather than staying pending —
    // which is the silent hang this whole module exists to remove. The
    // caller's own stream loop files its card and retries.
    expect(String(await outcome)).toMatch(/holds no stream/);
    ctx.quiesce();
  });

  it("joins the page's next stream when it is opened during an outage", async () => {
    // Arrange: the page's stream has dropped and has not reopened yet.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();
    daemon.endPageStream();
    await settle();

    // Act: a component reopens its watch during the outage, then the page's
    // stream comes back and attaches.
    const controller = new AbortController();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
    })();
    await vi.advanceTimersByTimeAsync(60_000);
    await settle();
    daemon.send(attached());
    await settle();

    // Assert: it subscribed onto the NEW stream rather than onto the dead one.
    expect(daemon.subscribes.map((req) => req.page)).toEqual(["page-1"]);
    controller.abort();
    ctx.quiesce();
  });

  it("surfaces a refused subscribe to the caller", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();
    daemon.refuseSubscribeWith(new ConnectError("no such feed token", Code.NotFound));

    // Act.
    const controller = new AbortController();
    const opened = (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Never reached.
      }
    })();

    // Assert: the daemon's own refusal, not something this layer invented.
    await expect(opened).rejects.toThrow(/no such feed token/);
    ctx.quiesce();
  });

  it("ends the subscription on the daemon when its caller cancels", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    const controller = new AbortController();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
    })();
    await settle();

    // Act.
    controller.abort();
    await settle();

    // Assert: a collapsed bubble stops costing the daemon work, rather than
    // leaving a subscription nothing will ever read.
    expect(daemon.unsubscribes.map((req) => req.subscription)).toEqual([
      daemon.subscribes[0].subscription,
    ]);
    ctx.quiesce();
  });

  it("cancels the page's stream when the page goes quiet", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const failures = new RecordingSink();
    const ctx = contextFor(client, failures);
    await settle();
    daemon.send(attached());
    await settle();

    // Act.
    ctx.quiesce();
    await settle();
    await vi.advanceTimersByTimeAsync(10_000);

    // Assert: a quiesced page does not reopen, so the workspace's departure
    // leaves no card behind for a link that is correctly gone.
    expect(daemon.streamOpens).toEqual(["WatchPage"]);
    expect(failures.reported).toEqual([]);
  });

  it("reopens the page's stream after it drops", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    // Act.
    daemon.endPageStream();
    await settle();
    await vi.advanceTimersByTimeAsync(60_000);
    await settle();

    // Assert: the ONE stream is standing again, so the subscriptions that
    // ended with it have something to reopen onto.
    expect(daemon.streamOpens.filter((name) => name === "WatchPage").length).toBeGreaterThan(1);
    ctx.quiesce();
  });

  it("reopens without filing the unreachable failure after the daemon's planned ending", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const sink = new RecordingSink();
    const ctx = contextFor(client, sink);
    await settle();
    daemon.send(attached());
    await settle();

    // Act: the daemon stands down in a planned exit, ending the page with its
    // `ending` frame.
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();
    await vi.advanceTimersByTimeAsync(60_000);
    await settle();

    // Assert: the page reopened, and nothing called the daemon unreachable.
    expect(daemon.streamOpens.filter((name) => name === "WatchPage").length).toBeGreaterThan(1);
    expect(sink.reported).not.toContain("daemonUnreachable");
    ctx.quiesce();
  });

  it("files the unreachable failure when the page's stream ends with no planned ending", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const sink = new RecordingSink();
    const ctx = contextFor(client, sink);
    await settle();
    daemon.send(attached());
    await settle();

    // Act: the link drops with no ending frame.
    daemon.endPageStream();
    await settle();

    // Assert.
    expect(sink.reported).toContain("daemonUnreachable");
    ctx.quiesce();
  });

  it("states the web view host's build on the host's own stream", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();

    // Act.
    const handle = startPageStreams(ctx, "webhost-1", { document: { case: "webhost", value: { webappBuild: "Web1" } } });
    await settle();

    // Assert.
    const document = daemon.pageRequests.find((r) => r.page === "webhost-1")?.document;
    expect(document?.case).toBe("webhost");
    expect(document?.case === "webhost" ? document.value.webappBuild : null).toBe("Web1");
    expect(document?.case === "webhost" ? document.value.reloadGeneration : null).toBeUndefined();
    handle.cancel();
    ctx.quiesce();
  });

  it("states the web view host's reload generation on the host's own stream", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();

    // Act.
    const handle = startPageStreams(ctx, "webhost-1", { document: { case: "webhost", value: { webappBuild: "Web1", reloadGeneration: 4 } } });
    await settle();

    // Assert.
    const document = daemon.pageRequests.find((r) => r.page === "webhost-1")?.document;
    expect(document?.case === "webhost" ? document.value.reloadGeneration : null).toBe(4);
    handle.cancel();
    ctx.quiesce();
  });

  it("states its workspace, and no host build, on a workspace page's stream", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();

    // Act.
    const ctx = contextFor(client, new RecordingSink());
    await settle();

    // Assert.
    const document = daemon.pageRequests.find((r) => r.page === "page-1")?.document;
    expect(document?.case).toBe("workspacePage");
    expect(document?.case === "workspacePage" ? document.value.workspace?.id : null).toBe(WORKSPACE.id);
    ctx.quiesce();
  });

  it("states the editor whose web view holds a workspace page on its stream", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();

    // Act.
    const ctx = contextFor(client, new RecordingSink(), fakePageSeen(), "emacs-41-x");
    await settle();

    // Assert.
    const document = daemon.pageRequests.find((r) => r.page === "page-1")?.document;
    expect(document?.case === "workspacePage" ? document.value.editor?.value : null).toBe("emacs-41-x");
    ctx.quiesce();
  });

  it("names no editor on a workspace page's stream when its address names none", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();

    // Act.
    const ctx = contextFor(client, new RecordingSink());
    await settle();

    // Assert.
    const document = daemon.pageRequests.find((r) => r.page === "page-1")?.document;
    expect(document?.case === "workspacePage" ? document.value.editor : null).toBeUndefined();
    ctx.quiesce();
  });

  it("is cancelled by its own handle", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const failures = new RecordingSink();
    const ctx = contextFor(client, failures);
    await settle();
    const handle: PageStreamsHandle = startPageStreams(ctx, "page-2");
    await settle();

    // Act.
    handle.cancel();
    await settle();
    await vi.advanceTimersByTimeAsync(60_000);

    // Assert: exactly the page's own stream plus the context's, and neither
    // reopened after the cancel.
    expect(daemon.streamOpens).toEqual(["WatchPage", "WatchPage"]);
    ctx.quiesce();
  });

  it("ends a subscription whose source finished, without an error", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    const controller = new AbortController();
    const outcome = (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
      return "concluded";
    })().then(
      (value) => value,
      (err: unknown) => err,
    );
    await settle();

    // Act.
    daemon.send(ended(daemon.subscribes[0].subscription, { case: "sourceEnded", value: {} }));
    await settle();

    // Assert: NOTHING FAILED — there is simply nothing further to push, and
    // the caller reads the clean conclusion a dedicated stream would have given
    // it rather than an error it would draw a card for.
    expect(await outcome).toBe("concluded");
    ctx.quiesce();
  });

  it("raises a failed subscription as the Connect error the dedicated rpc would have", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    const controller = new AbortController();
    const outcome = (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
      return null;
    })().then(
      () => null,
      (err: unknown) => err,
    );
    await settle();

    // Act.
    daemon.send(
      ended(daemon.subscribes[0].subscription, {
        case: "failed",
        value: { code: "not_found", message: "no such feed token" },
      }),
    );
    await settle();

    // Assert: THE SAME ERROR, KEYED ON THE SAME CODE. The view draws the card
    // its own rpc's failure would have drawn, because it is handed the same
    // ConnectError — a multiplexed subscription has no status of its own.
    const err = ConnectError.from(await outcome);
    expect(err.code).toBe(Code.NotFound);
    expect(err.rawMessage).toBe("no such feed token");
    ctx.quiesce();
  });

  it("raises a handed-away failure as an error naming its successor, as a dedicated stream's close does", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    const controller = new AbortController();
    const outcome = (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
      return null;
    })().then(
      () => null,
      (err: unknown) => err,
    );
    await settle();

    // Act.
    daemon.send(
      ended(daemon.subscribes[0].subscription, {
        case: "failed",
        value: {
          code: "failed_precondition",
          message: "WatchFooter closed the stream: transferring_away: handed away",
          handedAway: { address: "/sock/successor.sock" },
        },
      }),
    );
    await settle();

    // Assert.
    expect(successorOf(await outcome)).toBe("/sock/successor.sock");
    ctx.quiesce();
  });

  it("raises a withheld failure as an error marked withheld, as a dedicated stream's close is", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    const controller = new AbortController();
    const outcome = (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
      return null;
    })().then(
      () => null,
      (err: unknown) => err,
    );
    await settle();

    // Act.
    daemon.send(
      ended(daemon.subscribes[0].subscription, {
        case: "failed",
        value: {
          code: "failed_precondition",
          message: "WatchWebWorkspace closed the stream: not_visible: the workspace is not_visible",
          withheld: {},
        },
      }),
    );
    await settle();

    // Assert.
    expect(isWithheld(await outcome)).toBe(true);
    ctx.quiesce();
  });

  it("delivers the frames a failed subscription had already sent before raising", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    const seen: bigint[] = [];
    const controller = new AbortController();
    const outcome = (async () => {
      for await (const response of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        seen.push(response.footer?.strip?.clock?.turnStartedAtMs ?? 0n);
      }
    })().then(
      () => null,
      (err: unknown) => err,
    );
    await settle();

    // Act: a push, then the failure.
    daemon.send(footerPush(daemon.subscribes[0].subscription, 5n));
    daemon.send(
      ended(daemon.subscribes[0].subscription, {
        case: "failed",
        value: { code: "internal", message: "the resolver died" },
      }),
    );
    await settle();

    // Assert: the frame was TRUE WHEN IT WAS SENT, and nothing will resend it,
    // so the failure does not take the backlog down with it.
    expect(seen).toEqual([5n]);
    expect(ConnectError.from(await outcome).rawMessage).toBe("the resolver died");
    ctx.quiesce();
  });

  it("refuses a failure whose code is not a Connect code", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const failures = new RecordingSink();
    const ctx = contextFor(client, failures);
    await settle();
    daemon.send(attached());
    await settle();

    const controller = new AbortController();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
    })();
    await settle();

    // Act.
    daemon.send(
      ended(daemon.subscribes[0].subscription, {
        case: "failed",
        value: { code: "not_a_real_code", message: "whatever this is" },
      }),
    );
    await settle();

    // Assert: a daemon that spelled its own contract wrong is a MALFORMED
    // FRAME, filed as such. Minting `Code.Unknown` from it would draw a
    // plausible card for a wire nobody can trust.
    expect(failures.reported).toContain("frameUndecodable");
    controller.abort();
    ctx.quiesce();
  });

  it("draws nothing for an ending it had already dropped the subscription for", async () => {
    // Arrange: a subscription the caller cancels, which drops the id from the
    // page's map BEFORE `UnsubscribePage` is sent — so the daemon's
    // `unsubscribed` ending always arrives for an id this page no longer holds.
    const { client, daemon } = fakeDaemon();
    const failures = new RecordingSink();
    const ctx = contextFor(client, failures);
    await settle();
    daemon.send(attached());
    await settle();

    const controller = new AbortController();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
    })();
    await settle();
    const subscription = daemon.subscribes[0].subscription;
    controller.abort();
    await settle();

    // Act: the ending the daemon announces for the end this page asked for.
    daemon.send(ended(subscription, { case: "unsubscribed", value: {} }));
    await settle();

    // Assert: NOTHING HAPPENED THAT A READER DID NOT ASK FOR. No card, and the
    // record is debug — this is the ordinary shape of every unsubscribe, not
    // an event.
    expect(failures.reported).toEqual([]);
    ctx.quiesce();
  });

  it("refuses an ending that does not say how", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const failures = new RecordingSink();
    const ctx = contextFor(client, failures);
    await settle();
    daemon.send(attached());
    await settle();

    const controller = new AbortController();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
    })();
    await settle();

    // Act: the oneof unset, which is a contract violation and not a fourth
    // kind of ending.
    daemon.send(
      create(WatchPageResponseSchema, {
        frame: {
          case: "ended",
          value: create(PageSubscriptionEndedSchema, {
            subscription: daemon.subscribes[0].subscription,
          }),
        },
      }),
    );
    await settle();

    // Assert: surfaced loudly through the unreachable-arm path, never guessed
    // at as one of the three.
    expect(failures.reported).toContain("frameUndecodable");
    controller.abort();
    ctx.quiesce();
  });

  it("applies two views' interleaved frames in the order they arrived", async () => {
    // Arrange: two subscriptions of DIFFERENT kinds on the one stream, which
    // is the arrangement a dedicated stream apiece never had to order.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    const arrivals: string[] = [];
    const controller = new AbortController();
    void (async () => {
      for await (const response of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        arrivals.push(`footer:${response.footer?.strip?.clock?.turnStartedAtMs ?? 0n}`);
      }
    })();
    void (async () => {
      for await (const response of ctx.streams.watch("topbar", { workspace: WORKSPACE }, controller.signal)) {
        arrivals.push(`topbar:${response.topbar?.title?.text ?? ""}`);
      }
    })();
    await settle();
    const [footerSub, topbarSub] = daemon.subscribes.map((req) => req.subscription);

    // Act: alternate the two views on the single stream.
    daemon.send(footerPush(footerSub, 1n));
    daemon.send(topbarPush(topbarSub, "one"));
    daemon.send(footerPush(footerSub, 2n));
    daemon.send(topbarPush(topbarSub, "two"));
    await settle();

    // Assert: ARRIVAL ORDER, not per-view batching. One socket carries both,
    // so a frame the daemon wrote second must not be drawn first.
    expect(arrivals).toEqual(["footer:1", "topbar:one", "footer:2", "topbar:two"]);
    controller.abort();
    ctx.quiesce();
  });

  it("refuses a frame addressed to this subscription but carrying another view's payload", async () => {
    // Arrange: one topbar subscription.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    const seen: unknown[] = [];
    const controller = new AbortController();
    const outcome = (async () => {
      for await (const response of ctx.streams.watch("topbar", { workspace: WORKSPACE }, controller.signal)) {
        seen.push(response);
      }
    })().then(
      () => null,
      (err: unknown) => err,
    );
    await settle();

    // Act: the daemon addresses it correctly but sends a FOOTER payload.
    daemon.send(misaddressedPush(daemon.subscribes[0].subscription));
    await settle();

    // Assert: ONE UNREADABLE FRAME, not another view's state drawn as this
    // one's. The topbar never sees a footer, and the caller's own stream loop
    // is handed the malformed frame to file.
    expect(seen).toEqual([]);
    expect(String(await outcome)).toMatch(/asked for topbar and was sent footer/);
    ctx.quiesce();
  });

  it("does not deliver one view's frame to another view's subscription", async () => {
    // Arrange: two subscriptions, so a frame has more than one place to go.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    const footerSeen: bigint[] = [];
    const topbarSeen: string[] = [];
    const controller = new AbortController();
    void (async () => {
      for await (const response of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        footerSeen.push(response.footer?.strip?.clock?.turnStartedAtMs ?? 0n);
      }
    })();
    void (async () => {
      for await (const response of ctx.streams.watch("topbar", { workspace: WORKSPACE }, controller.signal)) {
        topbarSeen.push(response.topbar?.title?.text ?? "");
      }
    })();
    await settle();
    const [footerSub] = daemon.subscribes.map((req) => req.subscription);

    // Act: a push for the footer alone.
    daemon.send(footerPush(footerSub, 99n));
    await settle();

    // Assert: the id on the frame is what routes it, so a page holding many
    // views does not fan one view's push out to all of them.
    expect(footerSeen).toEqual([99n]);
    expect(topbarSeen).toEqual([]);
    controller.abort();
    ctx.quiesce();
  });

  it("records a SubscribePage its caller cancelled in flight as a cancel, never a transport failure", async () => {
    // Arrange: the daemon holds the subscribe unanswered, so the cancel lands
    // while the call is in flight, as a reconnect's does.
    const h = captureLogRecords();
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();
    daemon.holdNextSubscribe();
    const controller = new AbortController();
    const watching = (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Never reached.
      }
    })().catch(() => undefined);
    await settle();

    // Act.
    controller.abort();
    await watching;
    await settle();

    // Assert.
    const failures = (await forwardedRecords(h)).filter((r) => r.operation === "rpc.unary-transport-failure");
    expect([daemon.subscribes.length, failures.length, standingClientFailure()]).toEqual([1, 0, null]);
    ctx.quiesce();
  });

  it("leaves no subscription behind when its caller cancels", async () => {
    // Arrange: two subscriptions; one of them is a bubble's tail that will
    // collapse, which is the unbounded case the mux exists for.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();

    const kept = new AbortController();
    const collapsed = new AbortController();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, kept.signal)) {
        // Nothing to draw.
      }
    })();
    void (async () => {
      for await (const _ of ctx.streams.watch("topbar", { workspace: WORKSPACE }, collapsed.signal)) {
        // Nothing to draw.
      }
    })();
    await settle();
    const [keptSub, collapsedSub] = daemon.subscribes.map((req) => req.subscription);

    // Act.
    collapsed.abort();
    await settle();

    // Act again: the daemon pushes to the id that was just retired.
    daemon.send(topbarPush(collapsedSub, "after"));
    await settle();

    // Assert: exactly the collapsed one was ended, the kept one was not, and
    // a push for the retired id reaches nobody rather than reviving it.
    expect(daemon.unsubscribes.map((req) => req.subscription)).toEqual([collapsedSub]);
    expect(daemon.subscribes.map((req) => req.subscription)).toEqual([keptSub, collapsedSub]);
    kept.abort();
    ctx.quiesce();
  });
});

/** A context whose page stream runs against CLIENT, dialing DAEMON, which a test moves. */
function movableContextFor(
  client: ReturnType<typeof createAgentReplClient>,
  failures: FailureSink,
  daemon: DaemonOrigin,
): AppContext {
  return createAppContext({
    webappBuild: "test-webapp-build",
    client,
    workspace: WORKSPACE,
    ticker: createTicker(1000),
    failures,
    seen: fakePageSeen(),
    composerEnabled: false,
    page: "page-1",
    daemon,
  });
}

describe("the page's daemon moving", () => {
  it("reopens the page's stream at once, its old one still standing", async () => {
    // Arrange: the old daemon never ends the page's stream.
    const { client, daemon } = fakeDaemon();
    const origin = createDaemonOrigin("http://host.localhost:1");
    const ctx = movableContextFor(client, new RecordingSink(), origin);
    await settle();
    daemon.send(attached());
    await settle();

    // Act
    origin.set("http://host.localhost:2");
    await settle();

    // Assert: a second WatchPage with no clock advance.
    expect(daemon.streamOpens.filter((name) => name === "WatchPage")).toHaveLength(2);
    ctx.quiesce();
  });

  it("ends every subscription on the daemon being left", async () => {
    // Arrange
    const { client, daemon } = fakeDaemon();
    const origin = createDaemonOrigin("http://host.localhost:1");
    const ctx = movableContextFor(client, new RecordingSink(), origin);
    await settle();
    daemon.send(attached());
    await settle();
    let over = false;
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, new AbortController().signal)) {
        // Nothing to draw.
      }
      over = true;
    })();
    await settle();

    // Act
    origin.set("http://host.localhost:2");
    await settle();

    // Assert
    expect(over).toBe(true);
    ctx.quiesce();
  });

  it("holds a subscription opened at the move until the reopened stream attaches", async () => {
    // Arrange
    const { client, daemon } = fakeDaemon();
    const origin = createDaemonOrigin("http://host.localhost:1");
    const ctx = movableContextFor(client, new RecordingSink(), origin);
    await settle();
    daemon.send(attached());
    await settle();

    // Act: a watch opened in the same turn as the move, then the old run ends
    // late and the new one opens.
    origin.set("http://host.localhost:2");
    const controller = new AbortController();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
    })();
    await settle();
    const beforeAttach = daemon.subscribes.length;
    daemon.send(attached());
    await settle();

    // Assert: nothing was subscribed on the generation the move ended, and
    // the late end of the old run did not end the new generation either.
    expect([beforeAttach, daemon.subscribes.length]).toEqual([0, 1]);
    controller.abort();
    ctx.quiesce();
  });

  it("files no unreachable failure for a component stream that rides the page across the move", async () => {
    // Arrange: a component's standing stream on the page, subscribed.
    const { client, daemon } = fakeDaemon();
    const sink = new RecordingSink();
    const origin = createDaemonOrigin("http://host.localhost:1");
    const ctx = movableContextFor(client, sink, origin);
    await settle();
    daemon.send(attached());
    await settle();
    const handle = watchStream(ctx, {
      name: "WatchFooter",
      schema: WatchFooterResponseSchema,
      open: (_client, signal) => ctx.streams.watch("footer", { workspace: WORKSPACE }, signal),
      onPush: () => undefined,
    });
    await settle();

    // Act
    origin.set("http://host.localhost:2");
    await settle();
    daemon.send(attached());
    await settle();

    // Assert: it subscribed again on the reopened stream, and nothing called
    // the daemon unreachable.
    expect([daemon.subscribes.length, sink.reported]).toEqual([2, []]);
    handle.cancel();
    ctx.quiesce();
  });

  it("sends no UnsubscribePage to the daemon now named for a subscription the move ended", async () => {
    // Arrange
    const { client, daemon } = fakeDaemon();
    const origin = createDaemonOrigin("http://host.localhost:1");
    const ctx = movableContextFor(client, new RecordingSink(), origin);
    await settle();
    daemon.send(attached());
    await settle();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, new AbortController().signal)) {
        // Nothing to draw.
      }
    })();
    await settle();

    // Act
    origin.set("http://host.localhost:2");
    await settle();

    // Assert
    expect(daemon.unsubscribes).toEqual([]);
    ctx.quiesce();
  });
});

describe("the page's attachment", () => {
  /** A component's standing footer stream riding the page of CTX. */
  function footerStream(ctx: AppContext) {
    return watchStream(ctx, {
      name: "WatchFooter",
      schema: WatchFooterResponseSchema,
      open: (_client, signal) => ctx.streams.watch("footer", { workspace: WORKSPACE }, signal),
      onPush: () => undefined,
    });
  }

  it("echoes the attachment the daemon issued on a subscribe", async () => {
    // Arrange
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached(7n));
    await settle();

    // Act
    const handle = footerStream(ctx);
    await settle();

    // Assert
    expect(daemon.subscribes.map((req) => [req.attachment?.instance, req.attachment?.sequence])).toEqual([
      ["daemon-a", 7n],
    ]);
    handle.cancel();
    ctx.quiesce();
  });

  it("echoes the attachment a subscription was made under on its unsubscribe", async () => {
    // Arrange
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached(7n));
    await settle();
    const handle = footerStream(ctx);
    await settle();

    // Act
    handle.cancel();
    await settle();

    // Assert
    expect(daemon.unsubscribes.map((req) => [req.attachment?.instance, req.attachment?.sequence])).toEqual([
      ["daemon-a", 7n],
    ]);
    ctx.quiesce();
  });

  it("subscribes nothing on an attach that issued no attachment", async () => {
    // Arrange
    const { client, daemon } = fakeDaemon();
    const sink = new RecordingSink();
    const ctx = contextFor(client, sink);
    await settle();
    const handle = footerStream(ctx);

    // Act
    daemon.send(
      create(WatchPageResponseSchema, {
        frame: { case: "attached", value: create(PageAttachedSchema, { webappBuild: "test-webapp-build" }) },
      }),
    );
    await settle();

    // Assert: the frame is refused as malformed, and no subscribe is sent.
    expect([daemon.subscribes.length, sink.reported]).toEqual([0, ["frameUndecodable"]]);
    handle.cancel();
    ctx.quiesce();
  });

  it("reopens the page's stream when a subscribe answers page_gone under the current attachment", async () => {
    // Arrange
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached(1n));
    await settle();
    daemon.answerNextSubscribePageGone();

    // Act
    const handle = footerStream(ctx);
    await settle();

    // Assert: the page opened its stream a second time.
    expect(daemon.streamOpens).toEqual(["WatchPage", "WatchPage"]);
    handle.cancel();
    ctx.quiesce();
  });

  it("makes the subscription again under the next attachment after page_gone, filing nothing", async () => {
    // Arrange
    const { client, daemon } = fakeDaemon();
    const sink = new RecordingSink();
    const ctx = contextFor(client, sink);
    await settle();
    daemon.send(attached(1n));
    await settle();
    daemon.answerNextSubscribePageGone();
    const handle = footerStream(ctx);
    await settle();

    // Act: the reopened stream attaches under a new attachment.
    daemon.send(attached(2n));
    await settle();

    // Assert
    expect([daemon.subscribes.map((req) => req.attachment?.sequence), sink.reported]).toEqual([[1n, 2n], []]);
    handle.cancel();
    ctx.quiesce();
  });

  it("sends no unsubscribe for a subscribe that answered page_gone", async () => {
    // Arrange
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached(1n));
    await settle();
    daemon.answerNextSubscribePageGone();

    // Act
    const handle = footerStream(ctx);
    await settle();

    // Assert
    expect(daemon.unsubscribes).toEqual([]);
    handle.cancel();
    ctx.quiesce();
  });

  it("subscribes again at once when the serving daemon ends a relayed view, filing nothing", async () => {
    // Arrange
    const { client, daemon } = fakeDaemon();
    const sink = new RecordingSink();
    const ctx = contextFor(client, sink);
    await settle();
    daemon.send(attached(1n));
    await settle();
    const handle = footerStream(ctx);
    await settle();

    // Act
    daemon.send(ended(daemon.subscribes[0].subscription, { case: "moved", value: {} }));
    await settle();

    // Assert: a second subscription under the same attachment, and no failure.
    expect([daemon.subscribes.map((req) => req.attachment?.sequence), sink.reported]).toEqual([[1n, 1n], []]);
    handle.cancel();
    ctx.quiesce();
  });

  it("refuses a subscribe answer that names no outcome", async () => {
    // Arrange
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached(1n));
    await settle();
    daemon.answerNextSubscribeEmpty();

    // Act
    const outcome = (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, new AbortController().signal)) {
        // Nothing to draw.
      }
    })().then(
      () => null,
      (err: unknown) => err,
    );
    await settle();

    // Assert
    expect(String(await outcome)).toContain("SubscribePageResponse.result");
    ctx.quiesce();
  });
});

describe("the page mux and the client's link verdict", () => {
  afterEach(() => {
    clearClientFailures();
  });

  it("reports a subscription whose source finished, naming the subscription", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();
    const controller = new AbortController();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
    })();
    await settle();

    // Act.
    const subscription = daemon.subscribes[0].subscription;
    daemon.send(ended(subscription, { case: "sourceEnded", value: {} }));
    await settle();

    // Assert.
    expect(standingClientFailure()).toEqual({
      kind: "subscription_source_ended",
      substatus: "daemon unreachable",
      activity: `the ${subscription} page subscription ended (source_ended)`,
    });
    ctx.quiesce();
  });

  it("reports an UnsubscribePage that could not be delivered", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();
    daemon.refuseUnsubscribeWith(new ConnectError("no route", Code.Unavailable));
    const controller = new AbortController();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
    })();
    await settle();

    // Act: the page drops the subscription, which sends the unsubscribe.
    const subscription = daemon.subscribes[0].subscription;
    controller.abort();
    await settle();

    // Assert.
    expect(standingClientFailure()?.activity).toBe(
      `UnsubscribePage ${subscription} could not be delivered`,
    );
    ctx.quiesce();
  });
});

describe("a planned ending of the page's stream", () => {
  /** Hold a footer subscription on CTX's page, counting how its stream ends. */
  function holdFooter(ctx: AppContext): { ends: () => number; cancel: () => void } {
    let ends = 0;
    const handle = watchStream(ctx, {
      name: "WatchFooter",
      schema: WatchFooterResponseSchema,
      open: (_client, signal) => ctx.streams.watch("footer", { workspace: WORKSPACE }, signal),
      onPush: () => undefined,
      onEnd: () => {
        ends += 1;
      },
    });
    return { ends: () => ends, cancel: () => handle.cancel() };
  }

  it("reopens every subscription on it filing nothing", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const sink = new RecordingSink();
    const ctx = contextFor(client, sink);
    await settle();
    daemon.send(attached());
    await settle();
    const footer = holdFooter(ctx);
    await settle();

    // Act: the daemon hands the page on with its planned ending.
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();
    daemon.send(attached(2n));
    await settle();

    // Assert: the subscription ended once and was made again under the next
    // attachment, and nothing was filed.
    expect(footer.ends()).toBe(1);
    expect(daemon.subscribes.map((req) => req.attachment?.sequence)).toEqual([1n, 2n]);
    expect(sink.reported).toEqual([]);
    footer.cancel();
    ctx.quiesce();
  });

  it("records no transport failure for a subscription it ended", async () => {
    // Arrange.
    const h = captureLogRecords();
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();
    const footer = holdFooter(ctx);
    await settle();

    // Act.
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();

    // Assert.
    const records = await forwardedRecords(h);
    expect(records.map((r) => r.operation)).toContain("rpc.stream-ended-planned-reopen");
    expect(records.filter((r) => r.level.case === "error").map((r) => r.operation)).toEqual([]);
    footer.cancel();
    ctx.quiesce();
  });
});

describe("a page nobody sees", () => {
  it("attaches at boot though it is not seen", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();

    // Act.
    const ctx = contextFor(client, new RecordingSink(), fakePageSeen(false));
    await settle();

    // Assert: a preloaded tab still loads.
    expect(daemon.streamOpens.filter((name) => name === "WatchPage")).toHaveLength(1);
    ctx.quiesce();
  });

  it("attaches again, and subscribes nothing, after its stream ends", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const seen = fakePageSeen(false);
    const ctx = contextFor(client, new RecordingSink(), seen);
    await settle();
    daemon.send(attached());
    await settle();
    const controller = new AbortController();
    void (async () => {
      for (;;) {
        try {
          for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
            // Nothing to draw.
          }
        } catch {
          // The page detached; ask again, as a component's stream would.
        }
        if (controller.signal.aborted) return;
        await ctx.streams.awake(controller.signal);
        if (controller.signal.aborted) return;
      }
    })();
    await settle();
    const subscribedBefore = daemon.subscribes.length;

    // Act: a handover ends the page's stream, and time passes.
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();
    await vi.advanceTimersByTimeAsync(60_000);
    await settle();

    // Assert: the daemon counts the page's view by its stream
    // (2026-12-15 13:47:51, daemon.pageheld.views cause=emacs_only).
    expect(daemon.streamOpens.filter((name) => name === "WatchPage")).toHaveLength(2);
    expect(daemon.subscribes.length).toBe(subscribedBefore);
    controller.abort();
    ctx.quiesce();
  });

  it("subscribes again once a reader sees it", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const seen = fakePageSeen(false);
    const ctx = contextFor(client, new RecordingSink(), seen);
    await settle();
    daemon.send(attached());
    await settle();
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();
    daemon.send(attached(2n));
    await settle();
    const controller = new AbortController();
    void (async () => {
      for await (const _ of ctx.streams.watch("footer", { workspace: WORKSPACE }, controller.signal)) {
        // Nothing to draw.
      }
    })().catch(() => undefined);
    await settle();
    const subscribedWhileHidden = daemon.subscribes.length;

    // Act.
    seen.set(true);
    await settle();

    // Assert.
    expect([subscribedWhileHidden, daemon.subscribes.length]).toEqual([0, 1]);
    controller.abort();
    ctx.quiesce();
  });

  it("tells no attach listener while no reader sees it, and tells it once one does", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const seen = fakePageSeen(false);
    const ctx = contextFor(client, new RecordingSink(), seen);
    await settle();
    daemon.send(attached());
    await settle();
    let told = 0;
    ctx.streams.onAttached(() => {
      told += 1;
    });
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();
    daemon.send(attached(2n));
    await settle();
    const toldWhileHidden = told;

    // Act.
    seen.set(true);
    await settle();

    // Assert.
    expect([toldWhileHidden, told]).toEqual([0, 1]);
    ctx.quiesce();
  });

  it("tells no attach listener at its wake while its stream is not attached", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const seen = fakePageSeen(false);
    const ctx = contextFor(client, new RecordingSink(), seen);
    await settle();
    daemon.send(attached());
    await settle();
    let told = 0;
    ctx.streams.onAttached(() => {
      told += 1;
    });
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();

    // Act: a reader sees it before the reopened stream attaches.
    seen.set(true);
    await settle();

    // Assert.
    expect(told).toBe(0);
    ctx.quiesce();
  });

  it("refuses a subscription its cancel released from waiting on a reader", async () => {
    // Arrange: a handle of its own, whose page nobody sees.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    const handle = startPageStreams(ctx, "page-2", { seen: fakePageSeen(false) });
    await settle();
    daemon.send(attached());
    await settle();
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();
    let failure: unknown;
    void (async () => {
      for await (const _ of handle.watch("footer", { workspace: WORKSPACE }, new AbortController().signal)) {
        // Nothing to draw.
      }
    })().catch((err: unknown) => {
      failure = err;
    });
    await settle();

    // Act.
    handle.cancel();
    await settle();

    // Assert.
    expect([(failure as Error | undefined)?.name, daemon.subscribes.length]).toEqual(["PageDetached", 0]);
    ctx.quiesce();
  });

  it("holds every awake() until a reader sees it", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const seen = fakePageSeen(false);
    const ctx = contextFor(client, new RecordingSink(), seen);
    await settle();
    daemon.send(attached());
    await settle();
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();
    let woke = false;
    void ctx.streams.awake(new AbortController().signal).then(() => {
      woke = true;
    });
    await settle();
    const heldWhileHidden = woke;

    // Act.
    seen.set(true);
    await settle();

    // Assert.
    expect([heldWhileHidden, woke]).toEqual([false, true]);
    ctx.quiesce();
  });

  it("attaches only once again when a reader sees it", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const seen = fakePageSeen(false);
    const ctx = contextFor(client, new RecordingSink(), seen);
    await settle();
    daemon.send(attached());
    await settle();
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();

    // Act.
    seen.set(true);
    await settle();

    // Assert: the reopen did not wait for the reader, so seeing opens no more.
    expect(daemon.streamOpens.filter((name) => name === "WatchPage")).toHaveLength(2);
    ctx.quiesce();
  });

  it("resolves awake() at once on a page that is seen", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();
    let woke = false;

    // Act.
    void ctx.streams.awake(new AbortController().signal).then(() => {
      woke = true;
    });
    await settle();

    // Assert.
    expect(woke).toBe(true);
    ctx.quiesce();
  });

  it("resolves awake() when its signal aborts", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink(), fakePageSeen(false));
    await settle();
    daemon.send(attached());
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();
    const controller = new AbortController();
    let woke = false;
    void ctx.streams.awake(controller.signal).then(() => {
      woke = true;
    });

    // Act.
    controller.abort();
    await settle();

    // Assert.
    expect(woke).toBe(true);
    ctx.quiesce();
  });

  it("records that it went quiet and that it woke", async () => {
    // Arrange.
    const h = captureLogRecords();
    const { client, daemon } = fakeDaemon();
    const seen = fakePageSeen(false);
    const ctx = contextFor(client, new RecordingSink(), seen);
    await settle();
    daemon.send(attached());
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();

    // Act.
    seen.set(true);
    await settle();

    // Assert.
    const ops = (await forwardedRecords(h)).map((r) => r.operation);
    expect([ops.includes("rpc.page-dormant"), ops.includes("rpc.page-woken")]).toEqual([true, true]);
    ctx.quiesce();
  });
});

describe("the page's stream behind the in-place adoption", () => {
  it("does not attach again while the adoption is held", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();
    ctx.holdForAdoption();

    // Act: the incumbent's promotion ends the page's stream.
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();
    await vi.advanceTimersByTimeAsync(60_000);
    await settle();

    // Assert.
    expect(daemon.streamOpens.filter((name) => name === "WatchPage")).toHaveLength(1);
    ctx.quiesce();
  });

  it("attaches again once the adoption settles", async () => {
    // Arrange.
    const { client, daemon } = fakeDaemon();
    const ctx = contextFor(client, new RecordingSink());
    await settle();
    daemon.send(attached());
    await settle();
    ctx.holdForAdoption();
    daemon.send(pageEnding());
    daemon.endPageStream();
    await settle();

    // Act.
    ctx.adoptionSettled();
    await settle();

    // Assert.
    expect(daemon.streamOpens.filter((name) => name === "WatchPage")).toHaveLength(2);
    ctx.quiesce();
  });
});
