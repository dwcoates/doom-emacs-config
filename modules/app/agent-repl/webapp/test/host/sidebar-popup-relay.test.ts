// @vitest-environment jsdom
// The two ends of the daemon's relay of the sidebar's popups. See
// src/host/sidebar-popup-relay.ts.
import { afterEach, beforeEach, describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import { createRouterTransport } from "@connectrpc/connect";
import { AgentRepl } from "../../../proto/gen/ts/agentrepl/v1/service_pb";
import {
  RelaySidebarPopupResponseSchema,
  type RelaySidebarPopupRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_relay_sidebar_popup_pb";
import {
  ReplyToSidebarPopupResponseSchema,
  type ReplyToSidebarPopupRequest,
  type ReplyToSidebarPopupResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_reply_to_sidebar_popup_pb";
import {
  WatchSidebarPopupRepliesResponseSchema,
  type WatchSidebarPopupRepliesRequest,
  type WatchSidebarPopupRepliesResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_sidebar_popup_replies_pb";
import {
  WatchSidebarPopupsResponseSchema,
  type WatchSidebarPopupsResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_sidebar_popups_pb";
import { SidebarPopupToPageSchema, SidebarPopupToSidebarSchema } from "../../../proto/gen/ts/agentrepl/v1/sidebar_popup_relay_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { createTicker } from "../../src/clock.js";
import { createListeners } from "../../src/listeners.js";
import type { PresenceCause } from "../../src/presence.js";
import { createAgentReplClient } from "../../src/rpc/client.js";
import {
  fromPageChange,
  fromSidebarGesture,
  pagePopupRelay,
  sidebarPopupRelay,
  toPageChange,
  toSidebarGesture,
} from "../../src/host/sidebar-popup-relay.js";
import type { PagePopupMessage, PopupTransport, SidebarPopupMessage } from "../../src/host/sidebar-popups.js";
import { captureLogRecords } from "../log-capture.js";
import { testAppContext } from "../rpc/app-context.js";

/** A stream the test feeds by hand: pushes queue until the reader takes them. */
function handStream<T>() {
  const queued: T[] = [];
  let wake: (() => void) | null = null;
  let opened = 0;
  return {
    push(value: T): void {
      queued.push(value);
      wake?.();
    },
    opened: () => opened,
    async *iterate(signal: AbortSignal): AsyncGenerator<T> {
      opened += 1;
      while (!signal.aborted) {
        const next = queued.shift();
        if (next !== undefined) {
          yield next;
          continue;
        }
        await new Promise<void>((resolve) => {
          wake = resolve;
          signal.addEventListener("abort", () => resolve(), { once: true });
        });
        wake = null;
      }
    },
  };
}

/** Let every queued microtask and the router's own hops run. */
async function settle(): Promise<void> {
  for (let i = 0; i < 20; i++) await new Promise((resolve) => setTimeout(resolve, 0));
}

let relayed: RelaySidebarPopupRequest[];
let replied: ReplyToSidebarPopupRequest[];
let repliesAsked: WatchSidebarPopupRepliesRequest[];
let replyAnswer: () => ReplyToSidebarPopupResponse;
let popups: ReturnType<typeof handStream<WatchSidebarPopupsResponse>>;
let replies: ReturnType<typeof handStream<WatchSidebarPopupRepliesResponse>>;
let open: { close(): void }[];

function context() {
  const transport = createRouterTransport(({ service }) => {
    service(AgentRepl, {
      relaySidebarPopup: (req) => {
        relayed.push(req);
        return create(RelaySidebarPopupResponseSchema, { result: { case: "success", value: { outcome: { case: "delivered", value: { pages: 1 } } } } });
      },
      replyToSidebarPopup: (req) => {
        replied.push(req);
        return replyAnswer();
      },
      watchSidebarPopups: (_req, ctx) => popups.iterate(ctx.signal),
      watchSidebarPopupReplies: (req, ctx) => {
        repliesAsked.push(req);
        return replies.iterate(ctx.signal);
      },
    });
  });
  return testAppContext({
    client: createAgentReplClient(transport),
    ticker: createTicker(),
    failures: { report: () => {}, retract: () => {} },
    workspace: create(WorkspaceRefSchema, { id: "ws-a", dir: "/w/a" }),
    composerEnabled: false,
  });
}

/** A presence the test sets by hand. */
function handPresence(shown: boolean) {
  const listeners = createListeners<[boolean, PresenceCause]>();
  let now = shown;
  return {
    shown: () => now,
    onChange: (listener: (seen: boolean, cause: PresenceCause) => void): (() => void) => {
      const stop = listeners.add(listener);
      return () => void stop();
    },
    set(next: boolean): void {
      now = next;
      listeners.notify(next, "host");
    },
  };
}

const SHOW: SidebarPopupMessage = { kind: "show", key: "ws-b", revision: 3, html: "<div class=\"detail\"></div>", top: 40, bottom: 62 };

beforeEach(() => {
  relayed = [];
  replied = [];
  repliesAsked = [];
  replyAnswer = () =>
    create(ReplyToSidebarPopupResponseSchema, { result: { case: "success", value: { outcome: { case: "delivered", value: {} } } } });
  popups = handStream<WatchSidebarPopupsResponse>();
  replies = handStream<WatchSidebarPopupRepliesResponse>();
  open = [];
});

afterEach(() => {
  for (const transport of open) transport.close();
});

function keep<T extends { close(): void }>(transport: T): T {
  open.push(transport);
  return transport;
}

describe("the wire vocabulary", () => {
  it.each<SidebarPopupMessage>([SHOW, { kind: "hide", key: "ws-b" }, { kind: "dismissKey" }])("carries a $kind from the sidebar to the page whole", (message) => {
    const change = create(SidebarPopupToPageSchema, toPageChange(message, "sidebar-1"));
    expect(fromPageChange(change)).toEqual({ sidebar: "sidebar-1", message });
  });

  it.each<PagePopupMessage>([
    { kind: "pointer", key: "ws-b", inside: true },
    { kind: "pointer", key: "ws-b", inside: false },
    { kind: "click", key: "ws-b", revision: 3, path: [0, 2] },
    { kind: "input", key: "ws-b", revision: 3, path: [1], value: "typed" },
    { kind: "dismiss", key: "ws-b", cause: "press" },
    { kind: "dismiss", key: "ws-b", cause: "blur" },
    { kind: "dismiss", key: "ws-b", cause: "dismissKey" },
  ])("carries a $kind from the page to the sidebar whole", (message) => {
    const gesture = create(SidebarPopupToSidebarSchema, toSidebarGesture(message));
    expect(fromSidebarGesture(gesture)).toEqual(message);
  });

  it("reads nothing of a change of no arm, and records it at warn", () => {
    const capture = captureLogRecords();
    expect(fromPageChange(create(SidebarPopupToPageSchema, { sidebar: { page: "sidebar-1" } }))).toBeNull();
    capture.logger.flush();
    expect(capture.sent.find((r) => r.operation === "page.sidebar-popup.unreadable")?.level.case).toBe("warn");
  });

  it("reads nothing of a gesture of no arm, and records it at warn", () => {
    const capture = captureLogRecords();
    expect(fromSidebarGesture(create(SidebarPopupToSidebarSchema))).toBeNull();
    capture.logger.flush();
    expect(capture.sent.find((r) => r.operation === "sidebar.popup-relay.unreadable")?.level.case).toBe("warn");
  });
});

describe("the sidebar's end", () => {
  it("relays each change under its own token, in the order posted", async () => {
    // Arrange
    const ctx = context();
    const relay = keep(sidebarPopupRelay(ctx));

    // Act
    relay.post(SHOW);
    relay.post({ kind: "hide", key: "ws-b" });
    await settle();

    // Assert
    expect(relayed.map((r) => [r.change?.sidebar?.page, r.change?.change.case])).toEqual([
      [ctx.streams.page, "show"],
      [ctx.streams.page, "hide"],
    ]);
  });

  it("opens its reply stream under its own token and hears each gesture", async () => {
    // Arrange
    const ctx = context();
    const relay = keep(sidebarPopupRelay(ctx));
    const heard: PagePopupMessage[] = [];
    relay.onMessage((message) => heard.push(message));
    await settle();

    // Act
    replies.push(create(WatchSidebarPopupRepliesResponseSchema, { frame: { case: "gesture", value: toSidebarGesture({ kind: "pointer", key: "ws-b", inside: true }) } }));
    await settle();

    // Assert
    expect(repliesAsked.map((r) => r.sidebar?.page)).toEqual([ctx.streams.page]);
    expect(heard).toEqual([{ kind: "pointer", key: "ws-b", inside: true }]);
  });
});

describe("the page's end", () => {
  function pageEnd(shown: boolean) {
    const presence = handPresence(shown);
    const relay: PopupTransport<PagePopupMessage, SidebarPopupMessage> = keep(pagePopupRelay(context(), presence));
    const heard: SidebarPopupMessage[] = [];
    relay.onMessage((message) => heard.push(message));
    return { presence, relay, heard };
  }

  /** The sidebar's change MESSAGE, as the page's stream pushes it. */
  const pushChange = (message: SidebarPopupMessage): void =>
    popups.push(create(WatchSidebarPopupsResponseSchema, { frame: { case: "change", value: toPageChange(message, "sidebar-1") } }));

  it("hears the sidebar's changes while it is shown", async () => {
    // Arrange
    const { heard } = pageEnd(true);
    await settle();

    // Act
    pushChange(SHOW);
    await settle();

    // Assert
    expect(heard).toEqual([SHOW]);
  });

  it("holds no popup stream while it is not shown", async () => {
    // Arrange / Act
    pageEnd(false);
    await settle();

    // Assert
    expect(popups.opened()).toBe(0);
  });

  it("opens its popup stream when it is shown", async () => {
    // Arrange
    const { presence } = pageEnd(false);

    // Act
    presence.set(true);
    await settle();

    // Assert
    expect(popups.opened()).toBe(1);
  });

  it("drops the copy it draws when it stops being shown", async () => {
    // Arrange
    const { presence, heard } = pageEnd(true);
    await settle();
    pushChange(SHOW);
    await settle();

    // Act
    presence.set(false);

    // Assert
    expect(heard).toEqual([SHOW, { kind: "hide", key: "ws-b" }]);
  });

  it("answers the sidebar that showed the copy", async () => {
    // Arrange
    const { relay } = pageEnd(true);
    await settle();
    pushChange(SHOW);
    await settle();

    // Act
    relay.post({ kind: "click", key: "ws-b", revision: 3, path: [0] });
    await settle();

    // Assert
    expect(replied.map((r) => [r.sidebar?.page, r.gesture?.gesture.case])).toEqual([["sidebar-1", "click"]]);
  });

  it("drops its copy when the sidebar that showed it is gone", async () => {
    // Arrange
    replyAnswer = () =>
      create(ReplyToSidebarPopupResponseSchema, { result: { case: "success", value: { outcome: { case: "noSidebar", value: {} } } } });
    const { relay, heard } = pageEnd(true);
    await settle();
    pushChange(SHOW);
    await settle();

    // Act
    relay.post({ kind: "pointer", key: "ws-b", inside: true });
    await settle();

    // Assert
    expect(heard).toEqual([SHOW, { kind: "hide", key: "ws-b" }]);
  });

  it("refuses a gesture on a copy no sidebar showed, and records it at error", () => {
    // Arrange
    const capture = captureLogRecords();
    const { relay } = pageEnd(true);

    // Act
    const act = (): void => relay.post({ kind: "pointer", key: "ws-b", inside: true });

    // Assert
    expect(act).toThrow(/no sidebar showed/);
    capture.logger.flush();
    expect(capture.sent.find((r) => r.operation === "page.sidebar-popup.no-sidebar")?.level.case).toBe("error");
  });
});
