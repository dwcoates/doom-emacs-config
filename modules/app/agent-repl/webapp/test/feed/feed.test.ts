// @vitest-environment jsdom
import { createEditorIngressView } from "../../src/held/editor-ingress.js";
import { EDITOR_INGRESS_ID_PREFIX, HELD_ITEM_ATTRIBUTE } from "../../src/held/section.js";
import { pagePresence } from "../../src/presence.js";
import { CONVERSATION_DRAWN_ATTRIBUTE } from "../../src/feed/conversation-drawn.js";
import { createControl } from "../../src/control.js";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { onResponseHighlightStates } from "../../src/feed/response-highlight.js";
import { clone, create } from "@bufbuild/protobuf";
import { WatchFeedResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_feed_pb";
import {
  FeedBreadcrumbSchema,
  FeedPageSchema,
  FeedRowOrderSchema,
  FeedRowRevisionSchema,
  FeedRowSchema,
  type FeedRow,
} from "../../../proto/gen/ts/frontend/v1/feed_pb";
import {
  LoadFeedThroughResponseSchema,
  type LoadFeedThroughResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_load_feed_through_pb";
import { ConnectError, Code } from "@connectrpc/connect";
import { withOrder } from "../feed-order.js";
import { OpenFeedRequestSchema, OpenFeedResponseSchema, OpenFeedResumedSchema, type OpenFeedRequest, type OpenFeedResponse } from "../../../proto/gen/ts/agentrepl/v1/endpoint_open_feed_pb";
import { FoldMergeBubbleResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_fold_merge_bubble_pb";
import {
  clearClientFailures,
  onClientVerdict,
  standingClientFailure,
} from "../../src/rpc/link.js";
import { createFeedTail, latestEntry, mountFeed, rootRows } from "../../src/feed/feed.js";
import { COMPOSER_ENTRY_CLASS } from "../../src/feed/composer-entry.js";
import { SCROLL_FLOOR_CLASS } from "../../src/scroll.js";
import { JUMP_TO_TAIL_CLASS } from "../../src/feed/jump-to-tail.js";
import {
  SELECTED_ENTRY_CLASS,
  SELECTED_ROW_ATTRIBUTE,
} from "../../src/feed/selected-entry.js";
import {
  editorIngressEntry,
  Channel,
  feedId,
  harness,
  heldPromptItem,
  heldSection,
  childRow,
  mergeRow,
  openSuccess,
  page,
  push,
  pushHeld,
  pushSelection,
  liveRootHarness,
  responseRow,
  stubRenderers,
  scrollHost,
  subagentRow,
  thinkingRow,
  interimRow,
  tokenFor,
  toolCallRow,
  userPromptRow,
  type Harness,
  pagedRowContext,
} from "./harness.js";
import { fireResize } from "../resize-observer.js";
import {
  fireIntersection,
  intersectionObservers,
} from "../intersection-observer.js";
import { foldTitle } from "../../src/feed/title-fold.js";
import { HAS_MORE_CLASS } from "../../src/feed/bubble-more.js";
import { bubbleBox } from "../../src/feed/bubble-scroll.js";
import { createBubbleBody } from "../../src/bubble/body.js";
import { drawFeedResponse } from "../../src/feed/cards/response.js";
import { resetLoggingForTests } from "../../src/log.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";
import { createPresence } from "../../src/presence.js";
import { boxRect } from "../dom-rect.js";

beforeEach(() => {
  vi.useFakeTimers();
});
afterEach(() => {
  vi.useRealTimers();
});

async function settle(): Promise<void> {
  for (let i = 0; i < 40; i += 1) await vi.advanceTimersByTimeAsync(0);
}

/** Mount the feed into a fresh host inside a scroll box. */
function mount(h: Harness = harness(), clickZones?: readonly HTMLElement[]) {
  const { scroll, host } = scrollHost();
  const feed = mountFeed(host, h.ctx, {
    renderers: stubRenderers(),
    scrollBox: scroll,
    clickZones,
  });
  return { feed, host, h };
}

/** A viewport rect at TOP, HEIGHT tall, since jsdom lays out nothing. */
const domRect = (top: number, height: number) => (): DOMRect => boxRect({ top, height });

/**
 * Script the feed's scroll box as a 300px viewport at the page's top over
 * 2000px of content, the reader standing at scrollTop 100.
 */
function scriptFeedBox(scroll: HTMLElement): void {
  let top = 100;
  Object.defineProperties(scroll, {
    scrollHeight: { configurable: true, get: () => 2000 },
    clientHeight: { configurable: true, get: () => 300 },
    scrollTop: {
      configurable: true,
      get: () => top,
      set: (next: number) => {
        top = next;
      },
    },
  });
  scroll.getBoundingClientRect = domRect(0, 300);
}

describe("mountFeed: opening the root feed", () => {
  it("opens the ROOT feed, which is the absence of an address", async () => {
    const { h } = mount();
    await settle();
    expect(h.calls.openFeed[0]?.feed).toBeUndefined();
  });

  it("addresses the open to this page's workspace", async () => {
    const { h } = mount();
    await settle();
    expect(h.calls.openFeed[0]?.workspace?.id).toBe("ws-1");
  });

  it("paints the answered page", async () => {
    const h = harness({
      openFeed: (req) =>
        openSuccess(page([userPromptRow("p1", "hello")]), tokenFor(req)),
    });
    const { host } = mount(h);
    await settle();
    expect(host.querySelector('[data-feed-row="p1"]')).not.toBeNull();
  });

  it("tails the token the open minted", async () => {
    const { h } = mount();
    await settle();
    expect(h.calls.watchFeed[0]?.watch?.value).toBe("tok:root");
  });

  it("upserts what the tail pushes", async () => {
    const { h, channel } = liveRootHarness();
    const { host } = mount(h);
    await settle();
    channel.push(push(responseRow("r1")));
    await settle();
    expect(host.querySelector('[data-feed-row="r1"]')).not.toBeNull();
  });

  it("routes an image-overlay frame to the page's overlay rather than reading it as a row", async () => {
    // Arrange — a live tail, and an overlay that records what it is handed.
    const { h, channel } = liveRootHarness();
    const { scroll, host } = scrollHost();
    const applied: string[] = [];
    mountFeed(host, h.ctx, {
      renderers: stubRenderers(),
      scrollBox: scroll,
      imageOverlay: { apply: (overlay) => applied.push(overlay.state.case ?? "unset") },
    });
    await settle();
    // Act — an overlay frame (no row of its own).
    channel.push(
      create(WatchFeedResponseSchema, {
        imageOverlay: { state: { case: "open", value: { image: { src: "/feed-images/abc", alt: "" } } } },
      }),
    );
    await settle();
    // Assert
    expect(applied).toEqual(["open"]);
  });

  it("routes a composer-entry frame to the page's highlight rather than reading it as a row", async () => {
    // Arrange — a live tail.
    const { h, channel } = liveRootHarness();
    mount(h);
    await settle();
    // Act — a composer-entry frame (no row of its own).
    channel.push(
      create(WatchFeedResponseSchema, {
        composerEntry: { at: { case: "node", value: { row: { value: "r1" }, label: "3.1" } } },
      }),
    );
    await settle();
    // Assert — a line of that node drawn in that row is boxed.
    const row = document.createElement("article");
    row.setAttribute("data-feed-row", "r1");
    row.innerHTML = `<div class="mp-tree"><div class="mp-line" data-node="3.1" data-label-at="4ch" data-text-end="9ch"><span class="mp-prefix"><span class="mp-connectors">└── </span><span class="mp-label">3.1</span> </span><span class="mp-content">x</span></div></div>`;
    document.body.append(row);
    channel.push(create(WatchFeedResponseSchema, { composerEntry: { at: { case: "node", value: { row: { value: "r1" }, label: "3.1" } } } }));
    await settle();
    expect(row.querySelector(`.${COMPOSER_ENTRY_CLASS}`)).not.toBeNull();
  });

  it("routes a response-highlight frame to the page's highlight rather than reading it as a row", async () => {
    // Arrange — a live tail, and a listener standing for the page's highlight.
    const { h, channel } = liveRootHarness();
    mount(h);
    await settle();
    const told: string[] = [];
    const stop = onResponseHighlightStates(document, (state) => told.push(state.state.case ?? "unset"));
    // Act — a response-highlight frame (no row of its own).
    channel.push(
      create(WatchFeedResponseSchema, {
        responseHighlight: { state: { case: "taken", value: { row: { value: "r1" }, words: "entropy" } } },
      }),
    );
    await settle();
    // Assert
    stop();
    expect(told).toEqual(["taken"]);
  });

  it("routes a selection frame to the feed rather than reading it as a row", async () => {
    // Arrange — a live tail carrying a drawn response.
    const { h, channel } = liveRootHarness();
    const { host } = mount(h);
    await settle();
    channel.push(push(responseRow("r1")));
    await settle();
    // Act — a selection frame naming that row (no row of its own).
    channel.push(pushSelection({ response: "r1" }));
    await settle();
    // Assert — the row wears the selection mark, so the frame reached
    // applySelection rather than being rejected as a malformed row.
    expect(
      host
        .querySelector('[data-feed-row="r1"]')
        ?.getAttribute(SELECTED_ROW_ATTRIBUTE),
    ).toBe("response");
  });

  it("clears the selection mark when a clear frame arrives", async () => {
    // Arrange — a row selected on the live tail.
    const { h, channel } = liveRootHarness();
    const { host } = mount(h);
    await settle();
    channel.push(push(responseRow("r1")));
    channel.push(pushSelection({ response: "r1" }));
    await settle();
    // Act — the clear frame (double-escape).
    channel.push(pushSelection({ none: "returnToTail" }));
    await settle();
    // Assert
    expect(
      host
        .querySelector('[data-feed-row="r1"]')
        ?.hasAttribute(SELECTED_ROW_ATTRIBUTE),
    ).toBe(false);
  });

  it("draws nothing but stays alive when the daemon refuses the open", async () => {
    const h = harness({
      openFeed: () =>
        create(OpenFeedResponseSchema, {
          result: { case: "error", value: {} },
        }),
    });
    const { host } = mount(h);
    await settle();
    expect(host.querySelectorAll("[data-feed-row]")).toHaveLength(0);
  });

  it("opens no tail when the open was refused", async () => {
    const h = harness({
      openFeed: () =>
        create(OpenFeedResponseSchema, {
          result: { case: "error", value: {} },
        }),
    });
    const { h: used } = mount(h);
    await settle();
    expect(used.calls.watchFeed).toHaveLength(0);
  });
});

describe("mountFeed: telling Emacs the conversation is on screen", () => {
  /** Run as a page the host holds unshown: the state of every page loaded for an open. */
  function hiddenPage(): () => void {
    // Another mount in this file may have marked the shared document already.
    document.documentElement.removeAttribute(CONVERSATION_DRAWN_ATTRIBUTE);
    pagePresence().setShown(false);
    return () => {
      document.documentElement.removeAttribute(CONVERSATION_DRAWN_ATTRIBUTE);
      pagePresence().setShown(true);
    };
  }

  it("marks the page drawn once the opening page is applied", async () => {
    // Arrange
    const restore = hiddenPage();
    try {
      // Act
      mount();
      await settle();
      // Assert
      expect(document.documentElement.getAttribute(CONVERSATION_DRAWN_ATTRIBUTE)).toBe("page");
    } finally {
      restore();
    }
  });

  it("marks a refused open, so a held tab is not held forever", async () => {
    // Arrange
    const restore = hiddenPage();
    try {
      const h = harness({
        openFeed: () => create(OpenFeedResponseSchema, { result: { case: "error", value: {} } }),
      });
      // Act
      mount(h);
      await settle();
      // Assert
      expect(document.documentElement.getAttribute(CONVERSATION_DRAWN_ATTRIBUTE)).toBe("refused");
    } finally {
      restore();
    }
  });
});

describe("mountFeed: timing the root feed's open", () => {
  it("records the open's round trip at info", async () => {
    // Arrange
    const capture = captureLogRecords();

    // Act
    mount();
    await settle();

    // Assert
    const record = await forwardedRecord(capture, "feed.open-answered");
    expect([record.level.case, typeof record.context?.["rpc_ms"]]).toEqual(["info", "number"]);
  });

  it("records the ask at info before the answer", async () => {
    // Arrange
    const capture = captureLogRecords();

    // Act
    mount();
    await settle();

    // Assert
    await forwardedRecord(capture, "feed.open-answered");
    const ops = capture.sent.map((r) => r.operation);
    const asked = ops.indexOf("feed.open-asked");
    expect([asked >= 0, asked < ops.indexOf("feed.open-answered")]).toEqual([true, true]);
  });
});

describe("mountFeed: re-opening the tail", () => {
  /**
   * A daemon whose root page is whatever `pages` yields next, tailed on a
   * channel the test can close to kill the stream.
   */
  function reopening(pages: FeedRow[][]) {
    let served = 0;
    const { h, channel } = liveRootHarness({
      openFeed: (req) => {
        const rows = pages[Math.min(served, pages.length - 1)];
        served += 1;
        return openSuccess(page(rows), tokenFor(req));
      },
    });
    return { h, channel };
  }

  it("opens the feed again when the tail ends on its own", async () => {
    // Arrange
    const { h, channel } = reopening([[userPromptRow("p1", "cold")]]);
    mount(h);
    await settle();
    // Act
    channel.close();
    await vi.advanceTimersByTimeAsync(1_000);
    await settle();
    // Assert: the token pins the tail to its page, so a reopen re-opens.
    expect(h.calls.openFeed.length).toBeGreaterThan(1);
  });

  it("paints the fresh page over the rows on a reopen", async () => {
    // Arrange
    const { h, channel } = reopening([
      [userPromptRow("p1", "cold")],
      [userPromptRow("p2", "fresh")],
    ]);
    const { host } = mount(h);
    await settle();
    // Act
    channel.close();
    await vi.advanceTimersByTimeAsync(1_000);
    await settle();
    // Assert
    expect(host.querySelector('[data-feed-row="p2"]')).not.toBeNull();
  });

  it("drops a row the fresh page omits", async () => {
    // Arrange
    const { h, channel } = reopening([
      [userPromptRow("p1", "cold")],
      [userPromptRow("p2", "fresh")],
    ]);
    const { host } = mount(h);
    await settle();
    // Act
    channel.close();
    await vi.advanceTimersByTimeAsync(1_000);
    await settle();
    // Assert: a page is a whole view, so the reopen replaces rather than adds.
    expect(host.querySelector('[data-feed-row="p1"]')).toBeNull();
  });

  it("tails the token the reopen minted", async () => {
    // Arrange
    const { h, channel } = reopening([[userPromptRow("p1", "cold")]]);
    mount(h);
    await settle();
    // Act
    channel.close();
    await vi.advanceTimersByTimeAsync(1_000);
    await settle();
    // Assert
    expect(h.calls.watchFeed.at(-1)?.watch?.value).toBe("tok:root");
  });

  it("opens the feed once for the first attempt", async () => {
    // Arrange / Act
    const { h } = reopening([[userPromptRow("p1", "cold")]]);
    mount(h);
    await settle();
    // Assert: the open belongs to the stream, but only one attempt has run.
    expect(h.calls.openFeed).toHaveLength(1);
  });
});

describe("mountFeed: resuming the feed it holds", () => {
  /** ROW as the daemon published it at REVISION. */
  function revised(row: FeedRow, revision: string): FeedRow {
    const copy = clone(FeedRowSchema, row);
    copy.revision = create(FeedRowRevisionSchema, { digest: revision });
    return copy;
  }

  /** A resumed open's answer: ROWS newer than what is held, STANDING the whole page. */
  function resumedOpen(rows: FeedRow[], standing: string[], req: OpenFeedRequest): OpenFeedResponse {
    const answer = openSuccess(page(rows), tokenFor(req));
    if (answer.result.case === "success") {
      answer.result.value.resumed = create(OpenFeedResumedSchema, { standing: standing.map(feedId) });
    }
    return answer;
  }

  /**
   * A daemon whose first open answers FIRST whole and whose every reopen is a
   * resume answered by RESUMED, tailed on a channel the test closes.
   */
  function resuming(first: FeedRow[], resumed: (req: OpenFeedRequest) => OpenFeedResponse) {
    return liveRootHarness({
      openFeed: (req) => (req.resume === undefined ? openSuccess(page(first), tokenFor(req)) : resumed(req)),
    });
  }

  /** End the root tail and let its reopen run. */
  async function reopen(channel: { close(): void }): Promise<void> {
    channel.close();
    await vi.advanceTimersByTimeAsync(1_000);
    await settle();
  }

  it("asks for the whole newest page on its first open", async () => {
    // Arrange / Act
    const { h } = resuming([revised(userPromptRow("p1", "cold"), "r1")], (req) => resumedOpen([], [], req));
    mount(h);
    await settle();
    // Assert
    expect(h.calls.openFeed[0]?.resume).toBeUndefined();
  });

  it("names every row it holds at its revision when it opens the feed again", async () => {
    // Arrange
    const { h, channel } = resuming(
      [revised(userPromptRow("p1", "cold"), "r1"), revised(userPromptRow("p2", "warm"), "r2")],
      (req) => resumedOpen([], ["p1", "p2"], req),
    );
    mount(h);
    await settle();
    // Act
    await reopen(channel);
    // Assert
    const held = h.calls.openFeed[1]?.resume?.held.map((row) => [row.id?.value, row.revision?.digest]);
    expect(held).toEqual([["p1", "r1"], ["p2", "r2"]]);
  });

  it("draws nothing on a second attach that finds nothing newer", async () => {
    // Arrange
    const { h, channel } = resuming(
      [revised(userPromptRow("p1", "cold"), "r1"), revised(userPromptRow("p2", "warm"), "r2")],
      (req) => resumedOpen([], ["p1", "p2"], req),
    );
    const { host } = mount(h);
    await settle();
    const before = [...host.querySelectorAll("[data-feed-row]")];
    // Act
    await reopen(channel);
    // Assert: the very elements drawn at the first attach still stand, none rebuilt.
    expect([...host.querySelectorAll("[data-feed-row]")]).toEqual(before);
    expect(before).toHaveLength(2);
  });

  it("draws nothing for a row a resume sends again unchanged", async () => {
    // Arrange: a daemon that sends a row the reader holds as it holds it.
    const p1 = revised(userPromptRow("p1", "cold"), "r1");
    const { h, channel } = resuming([p1], (req) => resumedOpen([p1], ["p1"], req));
    const { host } = mount(h);
    await settle();
    const before = host.querySelector('[data-feed-row="p1"]');
    // Act
    await reopen(channel);
    // Assert
    expect(host.querySelector('[data-feed-row="p1"]')).toBe(before);
  });

  it("redraws a row that changed while the page held it", async () => {
    // Arrange
    const { h, channel } = resuming(
      [revised(userPromptRow("p1", "cold"), "r1")],
      (req) => resumedOpen([revised(userPromptRow("p1", "changed"), "r9")], ["p1"], req),
    );
    const { host } = mount(h);
    await settle();
    // Act
    await reopen(channel);
    // Assert
    expect(host.querySelector('[data-feed-row="p1"]')?.textContent).toContain("changed");
  });

  it("places a row that is new since the page held its feed", async () => {
    // Arrange
    const { h, channel } = resuming(
      [revised(userPromptRow("p1", "cold"), "r1")],
      (req) => resumedOpen([revised(userPromptRow("p2", "new"), "r2")], ["p1", "p2"], req),
    );
    const { host } = mount(h);
    await settle();
    // Act
    await reopen(channel);
    // Assert
    expect([...host.querySelectorAll("[data-feed-row]")].map((el) => el.getAttribute("data-feed-row"))).toEqual(["p1", "p2"]);
  });

  it("drops a held row the resumed page no longer names", async () => {
    // Arrange
    const { h, channel } = resuming(
      [revised(userPromptRow("p1", "cold"), "r1"), revised(userPromptRow("p2", "gone"), "r2")],
      (req) => resumedOpen([], ["p1"], req),
    );
    const { host } = mount(h);
    await settle();
    // Act
    await reopen(channel);
    // Assert
    expect(host.querySelector('[data-feed-row="p2"]')).toBeNull();
    expect(host.querySelector('[data-feed-row="p1"]')).not.toBeNull();
  });

  it("keeps a held row older than every row the resumed page names", async () => {
    // Arrange: P0 sorts before the resumed page's span.
    const { h, channel } = resuming(
      [revised(userPromptRow("p0", "older"), "r0"), revised(userPromptRow("p1", "cold"), "r1")],
      (req) => resumedOpen([], ["p1"], req),
    );
    const { host } = mount(h);
    await settle();
    // Act
    await reopen(channel);
    // Assert
    expect(host.querySelector('[data-feed-row="p0"]')).not.toBeNull();
  });

  it("places a resumed row again at the order key its daemon now gives it", async () => {
    // Arrange: the successor keys P1 after P2.
    const p1 = revised(userPromptRow("p1", "cold"), "r1");
    const p2 = revised(userPromptRow("p2", "warm"), "r2");
    const rekeyed = revised(userPromptRow("p1", "cold"), "r1-rekeyed");
    rekeyed.order = create(FeedRowOrderSchema, { key: `${p2.order?.key ?? ""}~` });
    const { h, channel } = resuming([p1, p2], (req) => resumedOpen([rekeyed], ["p2", "p1"], req));
    const { host } = mount(h);
    await settle();
    // Act
    await reopen(channel);
    // Assert
    expect([...host.querySelectorAll("[data-feed-row]")].map((el) => el.getAttribute("data-feed-row"))).toEqual(["p2", "p1"]);
  });

  it("holds a walk asked during a reopen until the reopen's page is placed", async () => {
    // Arrange: the reopen's answer is held in flight; the walk would page above P1.
    let answer: (response: OpenFeedResponse) => void = () => undefined;
    const p1 = revised(userPromptRow("p1", "cold"), "r1");
    const { h, channel } = liveRootHarness({
      openFeed: (req) =>
        req.resume === undefined
          ? openSuccess(page([p1], { hasMore: true }), tokenFor(req))
          : new Promise((resolve) => {
            answer = (response) => resolve(response);
          }),
    });
    const { host } = mount(h);
    await settle();
    await reopen(channel);
    // Act
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    const whileReopening = h.calls.getFeedPage.length;
    answer(resumedOpen([], ["p1"], h.calls.openFeed[1] ?? create(OpenFeedRequestSchema, {})));
    await settle();
    // Assert: the walk asked only once the reopen's page was placed.
    expect([whileReopening, h.calls.getFeedPage.length]).toEqual([0, 1]);
  });

  it("asks for nothing while its page is asleep, and resumes once it wakes", async () => {
    // Arrange: a page whose stream ended while nobody saw it.
    const { h, channel } = resuming([revised(userPromptRow("p1", "cold"), "r1")], (req) => resumedOpen([], ["p1"], req));
    let wake: () => void = () => undefined;
    const asleep = new Promise<void>((resolve) => {
      wake = resolve;
    });
    let woken = true;
    Object.assign(h.ctx, {
      streams: { ...h.ctx.streams, awake: () => (woken ? Promise.resolve() : asleep) },
    });
    mount(h);
    await settle();
    woken = false;
    // Act
    await reopen(channel);
    const whileAsleep = h.calls.openFeed.length;
    woken = true;
    wake();
    await settle();
    // Assert: only the first open ran until the page woke.
    expect([whileAsleep, h.calls.openFeed.length]).toEqual([1, 2]);
  });
});

describe("mountFeed: the bubble kinds", () => {
  /** A daemon whose ROOT page is ROWS and whose sub-feeds are empty. */
  function rootOnly(rows: FeedRow[]): Harness {
    return harness({
      openFeed: (req) =>
        openSuccess(page(req.feed === undefined ? rows : []), tokenFor(req)),
    });
  }

  it("gives a subagent bubble the subagent head", async () => {
    const h = rootOnly([subagentRow("b1")]);
    const { host } = mount(h);
    await settle();
    expect(host.querySelector(".subagent-head")).not.toBeNull();
  });

  it("gives a detached subagent the SAME head, the wrapper being placement only", async () => {
    const h = rootOnly([subagentRow("b1", { detached: true })]);
    const { host } = mount(h);
    await settle();
    expect(host.querySelector(".subagent-head")).not.toBeNull();
  });

  it("gives a merge bubble the merge head renderer", async () => {
    const h = rootOnly([mergeRow("m1")]);
    const { host } = mount(h);
    await settle();
    expect(host.querySelector(".stub-mergeHead")).not.toBeNull();
  });

  it("gives a merge bubble the merge BODY when it opens", async () => {
    const h = rootOnly([mergeRow("m1", false)]);
    const { host } = mount(h);
    await settle();
    expect(host.querySelector(".stub-mergeBody")).not.toBeNull();
  });

  it("opens a folded merge bubble when a push ships its fold open (the merge failed)", async () => {
    // Arrange
    const { h, channel } = liveRootHarness();
    mount(h);
    await settle();
    channel.push(push(mergeRow("m1", true)));
    await settle();
    // Act
    channel.push(push(mergeRow("m1", false)));
    await settle();
    // Assert
    expect(h.calls.openFeed.map((req) => req.feed?.value)).toContain("m1");
  });

  it("folds an open merge bubble when a push ships the daemon's success default folded", async () => {
    // Arrange
    const { h, channel } = liveRootHarness();
    const { host } = mount(h);
    await settle();
    channel.push(push(mergeRow("m1", false)));
    await settle();
    // Act
    channel.push(push(mergeRow("m1", true)));
    await settle();
    // Assert
    expect(host.querySelector<HTMLElement>(".bubble-fold")?.dataset.expanded).toBe("false");
  });

  it("opens a merge bubble whose recorded fold is the reader's open", async () => {
    // Arrange
    const h = rootOnly([mergeRow("m1", false, undefined, "reader")]);
    // Act
    mount(h);
    await settle();
    // Assert
    expect(h.calls.openFeed.map((req) => req.feed?.value)).toContain("m1");
  });

  it("refuses a merge row whose fold names no decider as an undecodable frame", async () => {
    // Arrange
    const row = mergeRow("m1", false);
    if (row.row.case !== "activity" || row.row.value.unit.case !== "merge") throw new Error("not a merge row");
    const fold = row.row.value.unit.value.head?.fold;
    if (fold === undefined) throw new Error("no fold");
    fold.decidedBy = { case: undefined };
    const { h, channel } = liveRootHarness();
    mount(h);
    await settle();
    // Act
    channel.push(push(row));
    await settle();
    // Assert
    expect(h.sink.reported).toEqual(["frameUndecodable"]);
  });

  it("draws a child's row as a bubble in the shared chrome, headed by the child head", async () => {
    const h = rootOnly([childRow("c1")]);
    const { host } = mount(h);
    await settle();
    const bubble = host.querySelector<HTMLElement>('[data-feed-row="c1"] .tool-card.bubble-fold');
    expect([
      bubble?.querySelector(".bubble-head .feed-child-name")?.textContent,
      bubble?.querySelector(".bubble-head .feed-child-head > .st")?.getAttribute("data-glyph"),
      bubble?.dataset.expanded,
    ]).toEqual(["fix-flaky", "dot", "false"]);
  });

  it("opens a child bubble's sub-feed by its row's own id on a click of its head", async () => {
    const h = rootOnly([childRow("c1")]);
    const { host } = mount(h);
    await settle();
    host.querySelector<HTMLElement>('[data-feed-row="c1"] .bubble-head')?.click();
    await settle();
    expect(h.calls.openFeed.map((req) => req.feed?.value)).toEqual([undefined, "c1"]);
  });

  it("opens an unfolded merge bubble's sub-feed by its own id", async () => {
    const h = rootOnly([mergeRow("m1", false)]);
    mount(h);
    await settle();
    expect(h.calls.openFeed.map((req) => req.feed?.value)).toEqual([
      undefined,
      "m1",
    ]);
  });
});

/**
 * A MERGE BUBBLE'S UPDATES NEVER MOVE THE FEED (owner ruling, 2026-10-08). The
 * fixture lays the root rows out from a height table in a 300px viewport, so
 * the tail owner reads real-looking edges for the rows the feed drew.
 */
describe("mountFeed: a row growing above a scrolled-away reader", () => {
  /** A mounted root feed whose rows are laid out from HEIGHTS by row id. */
  async function laidOut(rows: FeedRow[], heights: Record<string, number>) {
    const { h, channel } = liveRootHarness({
      openFeed: (req) => openSuccess(page(req.feed === undefined ? rows : []), tokenFor(req)),
    });
    const { scroll, host } = scrollHost();
    let top = 0;
    const total = (): number => Object.values(heights).reduce((sum, x) => sum + x, 0);
    Object.defineProperties(scroll, {
      scrollHeight: { configurable: true, get: total },
      clientHeight: { configurable: true, get: () => 300 },
      scrollTop: {
        configurable: true,
        get: () => top,
        set: (next: number) => (top = Math.min(Math.max(next, 0), Math.max(0, total() - 300))),
      },
    });
    scroll.getBoundingClientRect = domRect(0, 300);
    const feed = mountFeed(host, h.ctx, { renderers: stubRenderers(), scrollBox: scroll });
    await settle();
    const layOut = (): void => {
      let at = 0;
      for (const el of host.querySelectorAll<HTMLElement>(":scope > .feed-body > .feed-rows > [data-feed-row]")) {
        const id = el.getAttribute("data-feed-row") ?? "";
        const height = heights[id] ?? 0;
        const rowTop = at;
        el.getClientRects = () => [{}] as unknown as DOMRectList;
        el.getBoundingClientRect = () => domRect(rowTop - top, height)();
        at += height;
      }
    };
    layOut();
    // The first layout is a size change the tail owner hears about.
    fireResize(host);
    await settle();
    return {
      feed,
      scroll,
      channel,
      heights,
      top: (): number => top,
      /** The reader wheels to Y. */
      readerAt: (y: number): void => {
        scroll.dispatchEvent(new Event("wheel"));
        top = y;
        layOut();
        scroll.dispatchEvent(new Event("scroll"));
      },
      /** A row's height changes, and the next push of ROW lands. */
      grow: async (id: string, height: number, row: FeedRow): Promise<void> => {
        heights[id] = height;
        layOut();
        channel.push(push(row));
        await settle();
        layOut();
        fireResize(host);
        await settle();
      },
    };
  }

  it("keeps the rows under a scrolled-away reader still when any row above them grows", async () => {
    // Arrange — THE ANCHOR IS A ROOT ROW: the reader stands inside r2.
    const f = await laidOut([responseRow("r1"), responseRow("r2"), responseRow("r3")], { r1: 400, r2: 1000, r3: 1000 });
    f.readerAt(700);
    // Act
    await f.grow("r1", 600, responseRow("r1", "grown"));
    // Assert
    expect(f.top()).toBe(900);
    f.feed.dispose();
  });

  it("keeps the rows under a scrolled-away reader still when the merge bubble above them grows", async () => {
    // Arrange — the reader stands inside r2, below the merge bubble.
    const f = await laidOut([mergeRow("m1"), responseRow("r2"), responseRow("r3")], { m1: 400, r2: 1000, r3: 1000 });
    f.readerAt(700);
    // Act
    await f.grow("m1", 600, mergeRow("m1", true, "branch → trunk"));
    // Assert
    expect(f.top()).toBe(900);
    f.feed.dispose();
  });
});

describe("rootRows", () => {
  it("answers the root body's row list", () => {
    // Arrange
    const host = document.createElement("div");
    const body = document.createElement("div");
    body.className = "feed-body";
    const rows = document.createElement("div");
    rows.className = "feed-rows";
    body.append(rows);
    host.append(body);
    // Act
    const found = rootRows(host);
    // Assert
    expect(found).toBe(rows);
  });

  it("reports a host with no row list at ERROR", async () => {
    // Arrange
    const capture = captureLogRecords();
    // Act
    rootRows(document.createElement("div"));
    // Assert
    const record = await forwardedRecord(capture, "feed.root-rows-missing");
    expect(record.level.case).toBe("error");
  });
});

/**
 * A HELD PROMPT'S FIRST DRAW PARKS THE FEED (owner ruling, 2026-09-23): the
 * root feed's held section draws a held prompt's card for the first time, and
 * the feed parks at its tail and follows under the `promptHeld` cause, as a
 * sent prompt does.
 */
describe("mountFeed: a held prompt's first draw", () => {
  afterEach(() => {
    resetLoggingForTests();
  });

  /** A root feed whose open states SECTION, mounted in a scroll box with a held host. */
  async function mountedHeld(held = heldSection([heldPromptItem("prompt:t1", "t1")])) {
    const h = harness({ openFeed: (req) => openSuccess(page([]), tokenFor(req), held) });
    const scroll = document.createElement("div");
    const host = document.createElement("div");
    const heldHost = document.createElement("section");
    scroll.append(host, heldHost);
    document.body.replaceChildren(scroll);
    scriptFeedBox(scroll);
    const capture = captureLogRecords("debug");
    const feed = mountFeed(host, h.ctx, { renderers: stubRenderers(), scrollBox: scroll, held: { host: heldHost, editorIngress: createEditorIngressView() } });
    await settle();
    return { feed, scroll, heldHost, capture };
  }

  it("parks the feed at its tail", async () => {
    // Arrange / Act
    const m = await mountedHeld();
    // Assert
    expect(m.scroll.scrollTop).toBe(2000);
  });

  it("records the park under the promptHeld cause", async () => {
    // Arrange / Act
    const m = await mountedHeld();
    // Assert
    m.capture.logger.flush();
    await Promise.resolve();
    const moves = m.capture.sent.filter((r) => r.operation === "scroll.feed-moved");
    expect(moves.map((r) => (r.context as Record<string, unknown>).cause)).toContain("promptHeld");
  });

  it("logs the held prompt it parked for", async () => {
    // Arrange / Act
    const m = await mountedHeld();
    // Assert
    const record = await forwardedRecord(m.capture, "feed.held-prompt-parked");
    expect(record.context).toMatchObject({ turn: "t1" });
  });

  it("logs, and moves nothing, when the feed has no scroll box", async () => {
    // Arrange
    const host = document.createElement("div");
    const heldHost = document.createElement("section");
    const h = harness({
      openFeed: (req) => openSuccess(page([]), tokenFor(req), heldSection([heldPromptItem("prompt:t1", "t1")])),
    });
    const capture = captureLogRecords("debug");
    // Act
    mountFeed(host, h.ctx, { renderers: stubRenderers(), held: { host: heldHost, editorIngress: createEditorIngressView() } });
    await settle();
    // Assert
    const record = await forwardedRecord(capture, "feed.held-prompt-unparked");
    expect(record.context).toMatchObject({ turn: "t1" });
  });
});

/**
 * THE ROOT FEED'S HELD SECTION (held/section.ts): stated by the root feed's
 * open, changed by its watch's held frames, and settled into the rows in the
 * same frame that takes the item out.
 */
describe("mountFeed: the held section", () => {
  /** A root feed with a held host, tailing a channel the test drives. */
  async function mountedSection(held = heldSection([]), editorIngress = createEditorIngressView()) {
    const { h, channel } = liveRootHarness({ openFeed: (req) => openSuccess(page([responseRow("r1")]), tokenFor(req), held) });
    const scroll = document.createElement("div");
    const host = document.createElement("div");
    const heldHost = document.createElement("section");
    scroll.append(host, heldHost);
    document.body.replaceChildren(scroll);
    const feed = mountFeed(host, h.ctx, { renderers: stubRenderers(), scrollBox: scroll, held: { host: heldHost, editorIngress } });
    await settle();
    return { feed, host, heldHost, channel, h };
  }

  /** An editor ingress view already holding an entry under KEY. */
  const editorHolding = (key: string) => {
    const view = createEditorIngressView();
    view.set([editorIngressEntry(key)]);
    return view;
  };
  const editorCard = (heldHost: HTMLElement, key: string) =>
    heldHost.querySelector(`[${HELD_ITEM_ATTRIBUTE}="${EDITOR_INGRESS_ID_PREFIX}${key}"]`);

  it("draws no editor ingress entry while the root feed is live", async () => {
    // Act
    const m = await mountedSection(heldSection([]), editorHolding("k-1"));
    // Assert
    expect(editorCard(m.heldHost, "k-1")).toBeNull();
  });

  it("draws the editor's ingress entries once the root feed's tail ends", async () => {
    // Arrange
    const m = await mountedSection(heldSection([]), editorHolding("k-1"));
    // Act
    m.channel.close();
    await settle();
    // Assert
    expect(editorCard(m.heldHost, "k-1")).not.toBeNull();
  });

  it("draws the section the root feed's open states", async () => {
    const m = await mountedSection(heldSection([heldPromptItem("prompt:t1", "t1")]));
    expect(m.heldHost.querySelector('[data-held-turn="t1"]')).not.toBeNull();
  });

  it("redraws the section a held frame carries", async () => {
    // Arrange
    const m = await mountedSection();
    // Act
    m.channel.push(pushHeld(heldSection([heldPromptItem("prompt:t2", "t2")])));
    await settle();
    // Assert
    expect(m.heldHost.querySelector('[data-held-turn="t2"]')).not.toBeNull();
  });

  it("draws a settled prompt's row and drops its card in the one frame", async () => {
    // Arrange
    const m = await mountedSection(heldSection([heldPromptItem("p2", "t2")]));
    // Act
    m.channel.push(pushHeld(heldSection([]), [userPromptRow("p2", "held words")]));
    await settle();
    // Assert
    expect([m.host.querySelector('[data-feed-row="p2"]') !== null, m.heldHost.querySelector('[data-held-turn="t2"]')]).toEqual([
      true,
      null,
    ]);
  });

  it("hands a held frame's folds to the section, which flashes the entry folded into", async () => {
    // Arrange
    const m = await mountedSection(heldSection([heldPromptItem("prompt:t1", "t1"), heldPromptItem("prompt:t2", "t2")]));
    // Act
    m.channel.push(pushHeld(heldSection([heldPromptItem("prompt:t1", "t1")]), [], [["prompt:t2", "prompt:t1"]]));
    await settle();
    // Assert
    expect(m.heldHost.querySelector('[data-held-turn="t1"]')?.classList.contains("held-coalesce-flash")).toBe(true);
  });

  it("drops a row a held frame removes as its item returns to the section", async () => {
    // Arrange
    const m = await mountedSection();
    m.channel.push(pushHeld(heldSection([]), [userPromptRow("p2", "held words")]));
    await settle();
    // Act
    const removal = create(FeedRowSchema, { id: feedId("p2"), order: userPromptRow("p2", "x").order, row: { case: "removed", value: {} } });
    m.channel.push(pushHeld(heldSection([heldPromptItem("p2", "t2")]), [removal]));
    await settle();
    // Assert
    expect([m.host.querySelector('[data-feed-row="p2"]'), m.heldHost.querySelector('[data-held-turn="t2"]') !== null]).toEqual([
      null,
      true,
    ]);
  });

  it("refuses a root open that states no held section", async () => {
    // Arrange
    const h = harness({
      openFeed: (req) =>
        create(OpenFeedResponseSchema, {
          result: { case: "success", value: { page: page([]), watch: { value: tokenFor(req) } } },
        }),
    });
    const { scroll, host } = scrollHost();
    // Act
    mountFeed(host, h.ctx, { renderers: stubRenderers(), scrollBox: scroll });
    await settle();
    // Assert: no tail was opened on the malformed open.
    expect(h.calls.watchFeed).toHaveLength(0);
  });
});

/**
 * A SWITCH TO THIS WORKSPACE PARKS THE FEED (owner ruling, 2026-10-02): the
 * rail sees the roster's `current` move to this page's workspace and calls
 * `workspaceSelected`; the feed parks at its tail and follows.
 */
describe("mountFeed: workspaceSelected", () => {
  afterEach(() => {
    resetLoggingForTests();
  });

  it("parks the feed at its tail", async () => {
    // Arrange
    const { feed, host } = mount();
    await settle();
    const scroll = host.parentElement as HTMLElement;
    scriptFeedBox(scroll);
    // Act
    feed.workspaceSelected();
    // Assert
    expect(scroll.scrollTop).toBe(2000);
  });

  it("records the park under the workspaceSelected cause", async () => {
    // Arrange
    const { feed, host } = mount();
    await settle();
    scriptFeedBox(host.parentElement as HTMLElement);
    const capture = captureLogRecords("debug");
    // Act
    feed.workspaceSelected();
    // Assert
    const record = await forwardedRecord(capture, "scroll.feed-moved");
    expect((record.context as Record<string, unknown>).cause).toBe("workspaceSelected");
  });

  it("logs, and moves nothing, when the feed has no scroll box", async () => {
    // Arrange
    const host = document.createElement("div");
    const feed = mountFeed(host, harness().ctx, { renderers: stubRenderers() });
    await settle();
    const capture = captureLogRecords("debug");
    // Act
    feed.workspaceSelected();
    // Assert
    await expect(forwardedRecord(capture, "feed.workspace-selected-unparked")).resolves.toBeDefined();
  });
});

describe("mountFeed: selectDetachedWork", () => {
  /** A page whose rows are ROWS, for the root feed only. */
  function rootPage(rows: FeedRow[], crumbs: ReturnType<typeof crumb>[] = []) {
    return harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page(rows), tokenFor(req))
          : openSuccess(page([], { crumbs }), tokenFor(req)),
    });
  }

  function crumb(target: string, label: string) {
    return create(FeedBreadcrumbSchema, { target: feedId(target), label });
  }

  it("finds a row already drawn on the root feed", async () => {
    const { feed } = mount(rootPage([responseRow("r1")]));
    await settle();
    expect(await feed.selectDetachedWork(feedId("r1"))).toBe(true);
  });

  /** The card drawn in a row: the row's first element child. */
  function cardIn(
    host: HTMLElement,
    rowId: string,
  ): Element | null | undefined {
    return host.querySelector(`[data-feed-row="${rowId}"]`)?.firstElementChild;
  }

  it("marks the revealed row's card, so the reader's eye lands on it", async () => {
    const { feed, host } = mount(rootPage([responseRow("r1")]));
    await settle();
    await feed.selectDetachedWork(feedId("r1"));
    expect(cardIn(host, "r1")?.classList.contains(SELECTED_ENTRY_CLASS)).toBe(
      true,
    );
  });

  it("leaves the revealed row's full-width wrapper unmarked", async () => {
    const { feed, host } = mount(rootPage([responseRow("r1")]));
    await settle();
    await feed.selectDetachedWork(feedId("r1"));
    expect(
      host
        .querySelector('[data-feed-row="r1"]')
        ?.classList.contains(SELECTED_ENTRY_CLASS),
    ).toBe(false);
  });

  it("clears the mark once the eye has had time to land", async () => {
    const { feed, host } = mount(rootPage([responseRow("r1")]));
    await settle();
    await feed.selectDetachedWork(feedId("r1"));
    await vi.advanceTimersByTimeAsync(3000);
    expect(cardIn(host, "r1")?.classList.contains(SELECTED_ENTRY_CLASS)).toBe(
      false,
    );
  });

  /** The feed's scroll box, with rects scripted since jsdom lays out nothing. */
  function scripted(
    scroll: HTMLElement,
    host: HTMLElement,
    rowId: string,
    rowTop: number,
  ): void {
    scriptFeedBox(scroll);
    const row = host.querySelector<HTMLElement>(`[data-feed-row="${rowId}"]`);
    if (row === null) throw new Error(`row ${rowId} is not drawn`);
    row.getBoundingClientRect = domRect(rowTop, 100);
  }

  it("centers the selected detached-work card in the feed's viewport", async () => {
    // Arrange -- the card hangs 500..600 under a 300px viewport at 100.
    const { feed, host } = mount(rootPage([responseRow("r1")]));
    await settle();
    const scroll = host.parentElement as HTMLElement;
    scripted(scroll, host, "r1", 500);
    // Act
    await feed.selectDetachedWork(feedId("r1"));
    // Assert -- its midpoint (550) onto the viewport's (150): 100 + 400.
    expect(scroll.scrollTop).toBe(500);
  });

  it("centers the feed on a breadcrumb's target, as every jump does", async () => {
    // Arrange -- owner request, 2026-10-01: a breadcrumb is a jump, and every
    // jump centers its entry. (It used to mark its target and leave the
    // scroll to the reader.) The root page here carries a crumb naming its
    // own row.
    const h = harness({
      openFeed: (req) =>
        openSuccess(
          page([responseRow("r1")], { crumbs: [crumb("r1", "here")] }),
          tokenFor(req),
        ),
    });
    const { host } = mount(h);
    await settle();
    const scroll = host.parentElement as HTMLElement;
    scripted(scroll, host, "r1", 500);
    // Act
    host.querySelector<HTMLElement>(".feed-breadcrumb")?.click();
    await settle();
    // Assert -- the row is marked, and its midpoint (550) is on the viewport's
    // (150): 100 + 400.
    expect([
      cardIn(host, "r1")?.classList.contains(SELECTED_ENTRY_CLASS),
      scroll.scrollTop,
    ]).toEqual([true, 500]);
  });

  it("asks the daemon where an undrawn row lives", async () => {
    const h = rootPage([]);
    const { feed } = mount(h);
    await settle();
    await feed.selectDetachedWork(feedId("deep"));
    await settle();
    expect(h.calls.openFeed.map((req) => req.feed?.value)).toContain("deep");
  });

  it("walks the breadcrumbs top-down, expanding each container", async () => {
    const h = harness({
      openFeed: (req) => {
        if (req.feed === undefined)
          return openSuccess(page([subagentRow("b1")]), tokenFor(req));
        if (req.feed.value === "b1") {
          return openSuccess(page([responseRow("deep")]), tokenFor(req));
        }
        return openSuccess(
          page([], { crumbs: [crumb("b1", "Explore")] }),
          tokenFor(req),
        );
      },
    });
    const { feed } = mount(h);
    await settle();
    const revealed = await feed.selectDetachedWork(feedId("deep"));
    await settle();
    expect(revealed).toBe(true);
  });

  it("opens the containers selecting a nested head requires, then the head itself as the jump's entry", async () => {
    // Arrange: a subagent (inner) spawned by a subagent (b1); the probe of the
    // inner HEAD answers its own feed's crumbs, the head itself last.
    const h = harness({
      openFeed: (req) => {
        if (req.feed === undefined)
          return openSuccess(page([subagentRow("b1")]), tokenFor(req));
        if (req.feed.value === "b1")
          return openSuccess(page([subagentRow("inner")]), tokenFor(req));
        return openSuccess(
          page([], { crumbs: [crumb("b1", "lead"), crumb("inner", "worker")] }),
          tokenFor(req),
        );
      },
    });
    const { feed } = mount(h);
    await settle();

    // Act
    const revealed = await feed.selectDetachedWork(feedId("inner"));
    await settle();

    // Assert: the head was probed, b1 was opened to reach it, and the head
    // itself was opened last, by the landing (owner request, 2026-10-01: a
    // jump expands its entry). The walk never opened it.
    expect({
      revealed,
      opened: h.calls.openFeed.map((req) => req.feed?.value),
    }).toEqual({ revealed: true, opened: [undefined, "inner", "b1", "inner"] });
  });

  it("answers false when the target's feed cannot be opened (a shell bubble)", async () => {
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page([]), tokenFor(req))
          : create(OpenFeedResponseSchema, {
              result: { case: "error", value: {} },
            }),
    });
    const { feed } = mount(h);
    await settle();
    expect(await feed.selectDetachedWork(feedId("shell"))).toBe(false);
  });

  it("answers false when a breadcrumb names a bubble this feed does not hold", async () => {
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page([]), tokenFor(req))
          : openSuccess(
              page([], { crumbs: [crumb("ghost", "gone")] }),
              tokenFor(req),
            ),
    });
    const { feed } = mount(h);
    await settle();
    expect(await feed.selectDetachedWork(feedId("deep"))).toBe(false);
  });

  it("answers false when the walk finished without the row appearing", async () => {
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page([]), tokenFor(req))
          : openSuccess(page([]), tokenFor(req)),
    });
    const { feed } = mount(h);
    await settle();
    expect(await feed.selectDetachedWork(feedId("deep"))).toBe(false);
  });
});

describe("mountFeed: selectDetachedWork walks older pages (LoadFeedThrough)", () => {
  const pageFrame = (rows: FeedRow[], hasMore = true): LoadFeedThroughResponse =>
    create(LoadFeedThroughResponseSchema, {
      frame: { case: "page", value: page(rows, { hasMore }) },
    });
  const reachedFrame = (target: string): LoadFeedThroughResponse =>
    create(LoadFeedThroughResponseSchema, {
      frame: { case: "reached", value: { target: feedId(target) } },
    });
  const errorFrame = (
    cause: "notFound" | "historyUnavailable",
  ): LoadFeedThroughResponse =>
    create(LoadFeedThroughResponseSchema, {
      frame: {
        case: "error",
        value: {
          cause:
            cause === "notFound"
              ? { case: "notFound", value: {} }
              : { case: "historyUnavailable", value: { detail: "store down" } },
        },
      },
    });

  /** A root feed holding ROWS with older pages remaining; every sub-feed probe refuses. */
  function olderHarness(
    frames: LoadFeedThroughResponse[],
    rows: FeedRow[] = [responseRow("newest")],
  ) {
    return harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page(rows, { hasMore: true }), tokenFor(req))
          : create(OpenFeedResponseSchema, { result: { case: "error", value: {} } }),
      loadFeedThrough: async function* () {
        yield* frames;
      },
    });
  }

  const rowOrder = (host: HTMLElement) =>
    [...host.querySelectorAll("[data-feed-row]")].map((el) => el.getAttribute("data-feed-row"));

  it("makes no LoadFeedThrough call for a row already drawn", async () => {
    const h = olderHarness([]);
    const { feed } = mount(h);
    await settle();
    await feed.selectDetachedWork(feedId("newest"));
    expect(h.calls.loadFeedThrough).toHaveLength(0);
  });

  it("makes no LoadFeedThrough call when the root feed holds no older page", async () => {
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page([responseRow("newest")]), tokenFor(req))
          : create(OpenFeedResponseSchema, { result: { case: "error", value: {} } }),
    });
    const { feed } = mount(h);
    await settle();
    expect(await feed.selectDetachedWork(feedId("gone"))).toBe(false);
    expect(h.calls.loadFeedThrough).toHaveLength(0);
  });

  it("asks for the target by its own id, scoped to the workspace", async () => {
    const h = olderHarness([pageFrame([withOrder(responseRow("t"), "a")]), reachedFrame("t")]);
    const { feed } = mount(h);
    await settle();
    await feed.selectDetachedWork(feedId("t"));
    expect(h.calls.loadFeedThrough.map((r) => [r.workspace?.id, r.target?.value])).toEqual([["ws-1", "t"]]);
  });

  it("prepends each streamed page in order, then lands on the target", async () => {
    const h = olderHarness([
      pageFrame([withOrder(responseRow("p1"), "b")]),
      pageFrame([withOrder(responseRow("t"), "a")], false),
      reachedFrame("t"),
    ]);
    const { feed, host } = mount(h);
    await settle();
    const reached = await feed.selectDetachedWork(feedId("t"));
    expect({ reached, order: rowOrder(host) }).toEqual({
      reached: true,
      order: ["t", "p1", "newest"],
    });
  });

  it("marks the landed target's card after the walk", async () => {
    const h = olderHarness([pageFrame([withOrder(responseRow("t"), "a")]), reachedFrame("t")]);
    const { feed, host } = mount(h);
    await settle();
    await feed.selectDetachedWork(feedId("t"));
    expect(
      host.querySelector('[data-feed-row="t"]')?.firstElementChild?.classList.contains(SELECTED_ENTRY_CLASS),
    ).toBe(true);
  });

  it("keeps the pages and lands nothing when the target is not found", async () => {
    const h = olderHarness([pageFrame([withOrder(responseRow("p1"), "a")]), errorFrame("notFound")]);
    const { feed, host } = mount(h);
    await settle();
    const reached = await feed.selectDetachedWork(feedId("t"));
    expect({ reached, order: rowOrder(host), marked: host.querySelector(`.${SELECTED_ENTRY_CLASS}`) }).toEqual({
      reached: false,
      order: ["p1", "newest"],
      marked: null,
    });
  });

  it("does not invent a footer failure of its own when the target is not found", async () => {
    const h = olderHarness([errorFrame("notFound")]);
    const { feed } = mount(h);
    await settle();
    await feed.selectDetachedWork(feedId("t"));
    expect(standingClientFailure()).toBeNull();
  });

  it("keeps the pages already streamed when history becomes unavailable mid-walk", async () => {
    const h = olderHarness([
      pageFrame([withOrder(responseRow("p1"), "a")]),
      errorFrame("historyUnavailable"),
    ]);
    const { feed, host } = mount(h);
    await settle();
    const reached = await feed.selectDetachedWork(feedId("t"));
    expect({ reached, order: rowOrder(host) }).toEqual({ reached: false, order: ["p1", "newest"] });
  });

  it("reports a transport failure mid-walk and keeps the applied pages", async () => {
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page([responseRow("newest")], { hasMore: true }), tokenFor(req))
          : create(OpenFeedResponseSchema, { result: { case: "error", value: {} } }),
      loadFeedThrough: async function* () {
        yield pageFrame([withOrder(responseRow("p1"), "a")]);
        throw new ConnectError("link dropped", Code.Unavailable);
      },
    });
    const { feed, host } = mount(h);
    await settle();
    const reached = await feed.selectDetachedWork(feedId("t"));
    expect({ reached, order: rowOrder(host), failure: standingClientFailure()?.kind }).toEqual({
      reached: false,
      order: ["p1", "newest"],
      failure: "unary_transport",
    });
  });

  it("refuses a stream that ends without a terminal frame", async () => {
    const h = olderHarness([pageFrame([withOrder(responseRow("p1"), "a")])]);
    const { feed } = mount(h);
    await settle();
    await expect(feed.selectDetachedWork(feedId("t"))).rejects.toThrow(/terminal/);
  });

  it("disables the older control for the whole walk and re-enables it after", async () => {
    const gate = new Channel<LoadFeedThroughResponse>();
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page([responseRow("newest")], { hasMore: true }), tokenFor(req))
          : create(OpenFeedResponseSchema, { result: { case: "error", value: {} } }),
      loadFeedThrough: () => gate.iterate(),
    });
    const { feed, host } = mount(h);
    await settle();
    const control = () => host.querySelector<HTMLButtonElement>("[data-load-more]");
    // Act
    const walking = feed.selectDetachedWork(feedId("t"));
    await settle();
    const during = control()?.disabled;
    gate.push(pageFrame([withOrder(responseRow("t"), "a")]));
    await settle();
    const midWalk = control()?.disabled;
    gate.push(reachedFrame("t"));
    await walking;
    // Assert
    expect({ during, midWalk, after: control()?.disabled }).toEqual({
      during: true,
      midWalk: true,
      after: false,
    });
  });

  it("walks to a root container the crumbs name when the container's page is unloaded", async () => {
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page([responseRow("newest")], { hasMore: true }), tokenFor(req))
          : openSuccess(
              page([], { crumbs: [create(FeedBreadcrumbSchema, { target: feedId("sub"), label: "sub" })] }),
              tokenFor(req),
            ),
      loadFeedThrough: async function* () {
        yield reachedFrame("sub");
      },
    });
    const { feed } = mount(h);
    await settle();
    await feed.selectDetachedWork(feedId("inner"));
    expect(h.calls.loadFeedThrough.map((r) => r.target?.value)).toEqual(["sub"]);
  });

  it("walks at most once per selection", async () => {
    const h = olderHarness([reachedFrame("t")]);
    const { feed } = mount(h);
    await settle();
    expect(await feed.selectDetachedWork(feedId("t"))).toBe(false);
    expect(h.calls.loadFeedThrough).toHaveLength(1);
  });
});

/**
 * EVERY JUMP EXPANDS ITS ENTRY, CENTERS IT, AND CLOSES IT AGAIN ONCE WHOLLY OUT
 * OF VIEW (owner request, 2026-10-01). Only what the jump expanded is closed;
 * the reader's own expansions close when the reader returns to the tail.
 */
describe("mountFeed: a jump expands its entry and closes it once wholly out of view", () => {
  /** A tool card that is its own fold, as the real renderer draws one. */
  const toolCard = (): HTMLElement => {
    const el = document.createElement("div");
    el.className = "tool-card tool-fold";
    el.textContent = "card";
    return el;
  };

  /**
   * A mounted root feed holding two tool cards (t1, t2) apart, a subagent
   * bubble (b1) and a last response (r1), in a 300px viewport over 2000px.
   * BUBBLE answers the bubble's own OpenFeed.
   */
  async function jumping(
    bubble: () => ReturnType<typeof openSuccess> = () =>
      openSuccess(page([]), "tok:b1"),
    bubbleRow: FeedRow = subagentRow("b1"),
  ) {
    const rows = [
      toolCallRow("t1", "returned"),
      responseRow("r0"),
      toolCallRow("t2", "returned"),
      bubbleRow,
      responseRow("r1"),
    ];
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page(rows), tokenFor(req))
          : bubble(),
    });
    let revealRow:
      ((id: ReturnType<typeof feedId>) => Promise<boolean>) | undefined;
    const { scroll, host } = scrollHost();
    scriptFeedBox(scroll);
    const feed = mountFeed(host, h.ctx, {
      renderers: stubRenderers({
        simpleToolCall: toolCard,
        response: (_unit, rc) => {
          revealRow = rc.revealRow;
          return document.createElement("div");
        },
      }),
      scrollBox: scroll,
    });
    await settle();
    const row = (id: string): HTMLElement => {
      const el = host.querySelector<HTMLElement>(`[data-feed-row="${id}"]`);
      if (el === null) throw new Error(`row ${id} is not drawn`);
      return el;
    };
    const card = (id: string): HTMLElement => {
      const el = row(id).querySelector<HTMLElement>(".tool-fold");
      if (el === null) throw new Error(`row ${id} holds no card`);
      return el;
    };
    const open = (el: HTMLElement): boolean =>
      el.classList.contains("expanded");
    const bubbleOpen = (): boolean =>
      row("b1").getAttribute("data-expanded") === "true";
    /** The rows the reader scrolls the entry ID into view and wholly out again. */
    const seenThenLeft = (id: string): void => {
      fireIntersection(row(id), true);
      fireIntersection(row(id), false);
    };
    const cardJump = (): ((
      id: ReturnType<typeof feedId>,
    ) => Promise<boolean>) => {
      if (revealRow === undefined)
        throw new Error("no card was handed the row context");
      return revealRow;
    };
    return {
      feed,
      host,
      scroll,
      h,
      row,
      card,
      open,
      bubbleOpen,
      seenThenLeft,
      cardJump,
    };
  }

  it("expands the tool card the footer's jump lands on", async () => {
    // Arrange
    const j = await jumping();
    // Act
    await j.feed.selectDetachedWork(feedId("t1"));
    // Assert
    expect(j.open(j.card("t1"))).toBe(true);
    j.feed.dispose();
  });

  it("expands the subagent bubble the footer's jump lands on", async () => {
    // Arrange
    const j = await jumping();
    // Act
    await j.feed.selectDetachedWork(feedId("b1"));
    await settle();
    // Assert
    expect(j.bubbleOpen()).toBe(true);
    j.feed.dispose();
  });

  it("expands the entry a card's jump (a breadcrumb, a hook's gated call) lands on", async () => {
    // Arrange
    const j = await jumping();
    // Act
    await j.cardJump()(feedId("t1"));
    // Assert
    expect(j.open(j.card("t1"))).toBe(true);
    j.feed.dispose();
  });

  it("centers the entry it expanded, reading the expanded layout", async () => {
    // Arrange -- the expanded card hangs 500..600 under a 300px viewport at 100.
    const j = await jumping();
    j.scroll.scrollTop = 100;
    j.row("t1").getBoundingClientRect = domRect(500, 100);
    // Act
    await j.feed.selectDetachedWork(feedId("t1"));
    // Assert -- its midpoint (550) onto the viewport's (150): 100 + 400.
    expect(j.scroll.scrollTop).toBe(500);
    j.feed.dispose();
  });

  it("centers a card's jump under entryJumped", async () => {
    // Arrange
    const j = await jumping();
    j.row("t1").getBoundingClientRect = domRect(500, 100);
    const capture = captureLogRecords("debug");
    // Act
    await j.cardJump()(feedId("t1"));
    // Assert
    const record = await forwardedRecord(capture, "scroll.feed-moved");
    expect(record.context?.cause).toBe("entryJumped");
    j.feed.dispose();
  });

  it("keeps the jumped card open while any part of it is in view", async () => {
    // Arrange
    const j = await jumping();
    await j.feed.selectDetachedWork(feedId("t1"));
    // Act
    fireIntersection(j.row("t1"), true);
    // Assert
    expect(j.open(j.card("t1"))).toBe(true);
    j.feed.dispose();
  });

  it("closes the jumped card once it was seen and then left the view wholly", async () => {
    // Arrange
    const j = await jumping();
    await j.feed.selectDetachedWork(feedId("t1"));
    // Act
    j.seenThenLeft("t1");
    // Assert
    expect(j.open(j.card("t1"))).toBe(false);
    j.feed.dispose();
  });

  it("closes the jumped bubble once it was seen and then left the view wholly", async () => {
    // Arrange
    const j = await jumping();
    await j.feed.selectDetachedWork(feedId("b1"));
    await settle();
    // Act
    j.seenThenLeft("b1");
    // Assert
    expect(j.bubbleOpen()).toBe(false);
    j.feed.dispose();
  });

  it("keeps a merge bubble a jump opened open, with no watch that could close it", async () => {
    // Arrange
    const j = await jumping(undefined, mergeRow("b1"));
    await j.feed.selectDetachedWork(feedId("b1"));
    await settle();
    // Act -- nothing watches it, so no departure from the view can reach it.
    const watched = intersectionObservers().some(
      (r) => r.root === j.scroll && r.targets.has(j.row("b1")),
    );
    // Assert
    expect([j.bubbleOpen(), watched]).toEqual([true, false]);
    j.feed.dispose();
  });

  it("records no reader fold for a merge bubble a jump opened", async () => {
    // Arrange
    const j = await jumping(undefined, mergeRow("b1"));
    // Act
    await j.feed.selectDetachedWork(feedId("b1"));
    await settle();
    // Assert
    expect(j.h.calls.foldMergeBubble).toEqual([]);
    j.feed.dispose();
  });

  it("closes the card a card's jump expanded once it left the view wholly", async () => {
    // Arrange
    const j = await jumping();
    await j.cardJump()(feedId("t1"));
    // Act
    j.seenThenLeft("t1");
    // Assert
    expect(j.open(j.card("t1"))).toBe(false);
    j.feed.dispose();
  });

  it("leaves a card the reader opened by hand open when a jump lands on it and it leaves the view", async () => {
    // Arrange
    const j = await jumping();
    j.card("t1").click();
    await j.feed.selectDetachedWork(feedId("t1"));
    // Act -- nothing watches it, so only a fire that can reach it is asserted on.
    const watched = intersectionObservers().some(
      (r) =>
        r.root === j.scroll &&
        r.targets.has(j.row("t1")) &&
        r.rootMargin === "0px 0px 0px 0px",
    );
    // Assert
    expect([j.open(j.card("t1")), watched]).toEqual([true, false]);
    j.feed.dispose();
  });

  it("leaves a jumped card the reader then toggled by hand as they left it", async () => {
    // Arrange -- the jump opens it; the reader closes and reopens it.
    const j = await jumping();
    await j.feed.selectDetachedWork(feedId("t1"));
    j.card("t1").click();
    j.card("t1").click();
    // Act
    const watched = intersectionObservers().some(
      (r) =>
        r.root === j.scroll &&
        r.targets.has(j.row("t1")) &&
        r.rootMargin === "0px 0px 0px 0px",
    );
    // Assert
    expect([j.open(j.card("t1")), watched]).toEqual([true, false]);
    j.feed.dispose();
  });

  it("keeps a first jump's watch when a second jump lands on another entry", async () => {
    // Arrange
    const j = await jumping();
    await j.feed.selectDetachedWork(feedId("t1"));
    await j.feed.selectDetachedWork(feedId("t2"));
    fireIntersection(j.row("t2"), true);
    // Act
    j.seenThenLeft("t1");
    // Assert
    expect([j.open(j.card("t1")), j.open(j.card("t2"))]).toEqual([false, true]);
    j.feed.dispose();
  });

  it("does not close a jumped card whose row was removed rather than scrolled away", async () => {
    // Arrange
    const j = await jumping();
    await j.feed.selectDetachedWork(feedId("t1"));
    const row = j.row("t1");
    const card = j.card("t1");
    fireIntersection(row, true);
    row.remove();
    // Act
    fireIntersection(row, false);
    // Assert
    expect(j.open(card)).toBe(true);
    j.feed.dispose();
  });

  it("files a bubble the daemon would not open for the jump in the failure sink", async () => {
    // Arrange
    const j = await jumping(() =>
      create(OpenFeedResponseSchema, { result: { case: "error", value: {} } }),
    );
    // Act
    await j.feed.selectDetachedWork(feedId("b1"));
    // Assert
    expect(j.h.sink.reported).toContain("controlPlaneFailed");
    j.feed.dispose();
  });

  it("logs a bubble the daemon would not open for the jump at ERROR", async () => {
    // Arrange
    const j = await jumping(() =>
      create(OpenFeedResponseSchema, { result: { case: "error", value: {} } }),
    );
    const capture = captureLogRecords();
    // Act
    await j.feed.selectDetachedWork(feedId("b1"));
    // Assert
    const record = await forwardedRecord(capture, "feed.jump-expand-failed");
    expect([record.level.case, record.context?.row]).toEqual(["error", "b1"]);
    j.feed.dispose();
  });

  it("still centers and marks the entry whose bubble would not open", async () => {
    // Arrange
    const j = await jumping(() =>
      create(OpenFeedResponseSchema, { result: { case: "error", value: {} } }),
    );
    // Act
    const landed = await j.feed.selectDetachedWork(feedId("b1"));
    // Assert
    expect(landed).toBe(true);
    j.feed.dispose();
  });

  it("closes a container the walk opened once it left the view wholly", async () => {
    // Arrange -- the target sits inside b1's sub-feed; the probe's crumbs name b1.
    const h = harness({
      openFeed: (req) => {
        if (req.feed === undefined)
          return openSuccess(page([subagentRow("b1")]), tokenFor(req));
        if (req.feed.value === "b1")
          return openSuccess(page([responseRow("deep")]), tokenFor(req));
        return openSuccess(
          page([], {
            crumbs: [
              create(FeedBreadcrumbSchema, {
                target: feedId("b1"),
                label: "Explore",
              }),
            ],
          }),
          tokenFor(req),
        );
      },
    });
    const { feed, host } = mount(h);
    await settle();
    await feed.selectDetachedWork(feedId("deep"));
    await settle();
    const b1 = host.querySelector<HTMLElement>(
      '[data-feed-row="b1"]',
    ) as HTMLElement;
    // Act
    fireIntersection(b1, true);
    fireIntersection(b1, false);
    // Assert
    expect(b1.getAttribute("data-expanded")).toBe("false");
    feed.dispose();
  });
});

/**
 * THE READER RETURNING TO THE TAIL CLOSES EVERY EXPANDED ENTRY (owner ruling,
 * 2026-10-01): the ones the reader opened by hand, which scrolling away from
 * never closes, and any a jump opened that are still open, each once.
 */
describe("mountFeed: returning to the tail closes every expanded entry", () => {
  /**
   * A mounted root feed (a tool card t1, a subagent bubble b1, a last response
   * r1) in a 300px viewport over 2000px, the reader wheeled up to 100 with the
   * last row out of view.
   */
  async function awayFromTail(
    rows: FeedRow[] = [
      toolCallRow("t1", "returned"),
      subagentRow("b1"),
      responseRow("r1"),
    ],
  ) {
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page(rows), tokenFor(req))
          : openSuccess(page([]), tokenFor(req)),
    });
    const { scroll, host } = scrollHost();
    scriptFeedBox(scroll);
    const feed = mountFeed(host, h.ctx, {
      renderers: stubRenderers({
        simpleToolCall: () => {
          const el = document.createElement("div");
          el.className = "tool-card tool-fold";
          return el;
        },
      }),
      scrollBox: scroll,
    });
    await settle();
    scroll.dispatchEvent(new Event("wheel"));
    scroll.scrollTop = 100;
    scroll.dispatchEvent(new Event("scroll"));
    const row = (id: string): HTMLElement =>
      host.querySelector<HTMLElement>(`[data-feed-row="${id}"]`) as HTMLElement;
    const card = (): HTMLElement =>
      row("t1").querySelector<HTMLElement>(".tool-fold") as HTMLElement;
    /** The reader wheels back down until the last row shows. */
    const backToTail = (): void => {
      row("r1").getBoundingClientRect = domRect(250, 50);
      scroll.dispatchEvent(new Event("wheel"));
      scroll.scrollTop = 1700;
      scroll.dispatchEvent(new Event("scroll"));
    };
    return { feed, host, scroll, row, card, backToTail };
  }

  it("keeps a card the reader opened by hand open while they scroll away from it", async () => {
    // Arrange
    const t = await awayFromTail();
    t.card().click();
    // Act
    t.scroll.dispatchEvent(new Event("wheel"));
    t.scroll.scrollTop = 50;
    t.scroll.dispatchEvent(new Event("scroll"));
    // Assert
    expect(t.card().classList.contains("expanded")).toBe(true);
    t.feed.dispose();
  });

  it("closes a card the reader opened by hand once they return to the tail", async () => {
    // Arrange
    const t = await awayFromTail();
    t.card().click();
    // Act
    t.backToTail();
    // Assert
    expect(t.card().classList.contains("expanded")).toBe(false);
    t.feed.dispose();
  });

  it("closes a bubble the reader opened by hand once they return to the tail", async () => {
    // Arrange
    const t = await awayFromTail();
    t.row("b1").querySelector<HTMLElement>(".bubble-head")?.click();
    await settle();
    // Act
    t.backToTail();
    // Assert
    expect(t.row("b1").getAttribute("data-expanded")).toBe("false");
    t.feed.dispose();
  });

  it("keeps open a card still in view when the reader returns to the tail", async () => {
    // Arrange
    const t = await awayFromTail();
    t.card().click();
    t.row("t1").getBoundingClientRect = domRect(280, 50);
    // Act
    t.backToTail();
    // Assert
    expect(t.card().classList.contains("expanded")).toBe(true);
    t.feed.dispose();
  });

  it("keeps open a bubble still in view when the reader returns to the tail", async () => {
    // Arrange
    const t = await awayFromTail();
    t.row("b1").querySelector<HTMLElement>(".bubble-head")?.click();
    await settle();
    t.row("b1").getBoundingClientRect = domRect(100, 50);
    // Act
    t.backToTail();
    // Assert
    expect(t.row("b1").getAttribute("data-expanded")).toBe("true");
    t.feed.dispose();
  });

  it("keeps a merge bubble the reader opened open when they return to the tail", async () => {
    // Arrange
    const t = await awayFromTail([
      toolCallRow("t1", "returned"),
      mergeRow("m1"),
      responseRow("r1"),
    ]);
    t.row("m1").querySelector<HTMLElement>(".bubble-head")?.click();
    await settle();
    // Act
    t.backToTail();
    // Assert
    expect(t.row("m1").getAttribute("data-expanded")).toBe("true");
    t.feed.dispose();
  });

  it("counts no merge bubble among the entries the return to the tail closed", async () => {
    // Arrange
    const t = await awayFromTail([
      toolCallRow("t1", "returned"),
      mergeRow("m1"),
      responseRow("r1"),
    ]);
    t.row("m1").querySelector<HTMLElement>(".bubble-head")?.click();
    await settle();
    t.card().click();
    const capture = captureLogRecords();
    // Act
    t.backToTail();
    // Assert
    const record = await forwardedRecord(capture, "feed.tail-reached-collapse");
    expect(record.context).toEqual(expect.objectContaining({ sections: 1, bubbles: 0 }));
    t.feed.dispose();
  });

  it("closes an entry a jump opened once, dropping its watch, when the reader returns to the tail", async () => {
    // Arrange
    const t = await awayFromTail();
    await t.feed.selectDetachedWork(feedId("b1"));
    await settle();
    const capture = captureLogRecords();
    // Act
    t.backToTail();
    // Assert -- one collapse, and nothing watches the row to close it again.
    capture.logger.flush();
    await Promise.resolve();
    const collapses = capture.sent.filter(
      (r) => r.operation === "feed.bubble-collapse",
    ).length;
    const watched = intersectionObservers().some(
      (r) =>
        r.root === t.scroll &&
        r.targets.has(t.row("b1")) &&
        r.rootMargin === "0px 0px 0px 0px",
    );
    expect([collapses, watched]).toEqual([1, false]);
    t.feed.dispose();
  });

  it("records the return at INFO with what it closed", async () => {
    // Arrange
    const t = await awayFromTail();
    t.card().click();
    const capture = captureLogRecords();
    // Act
    t.backToTail();
    // Assert
    const record = await forwardedRecord(capture, "feed.tail-reached-collapse");
    expect([record.level.case, record.context]).toEqual([
      "info",
      expect.objectContaining({ sections: 1, bubbles: 0 }),
    ]);
    t.feed.dispose();
  });
});

describe("mountFeed: disposal", () => {
  it("empties its host", async () => {
    const { feed, host } = mount();
    await settle();
    feed.dispose();
    expect(host.children).toHaveLength(0);
  });

  it("stops upserting once disposed", async () => {
    const { h, channel } = liveRootHarness();
    const { feed, host } = mount(h);
    await settle();
    feed.dispose();
    channel.push(push(responseRow("late")));
    await settle();
    expect(host.querySelector('[data-feed-row="late"]')).toBeNull();
  });
});

describe("mountFeed: the scroll box", () => {
  it("mounts and paints a feed with no scroll box at all", async () => {
    // Arrange: a host with no parent and no scrollBox named — there is then no
    // tail to follow, and the feed must still draw.
    const h = harness({
      openFeed: (req) =>
        openSuccess(page([userPromptRow("p1", "hello")]), tokenFor(req)),
    });
    const host = document.createElement("div");
    document.body.replaceChildren();
    // Act
    const feed = mountFeed(host, h.ctx, { renderers: stubRenderers() });
    await settle();
    // Assert
    expect(host.querySelector('[data-feed-row="p1"]')).not.toBeNull();
    feed.dispose();
  });

  it("takes the host's own parent as the scroll box when none is named", async () => {
    // Arrange
    const { host } = scrollHost();
    const h = harness({
      openFeed: (req) =>
        openSuccess(page([userPromptRow("p1", "hello")]), tokenFor(req)),
    });
    // Act
    const feed = mountFeed(host, h.ctx, { renderers: stubRenderers() });
    await settle();
    // Assert
    expect(host.querySelector('[data-feed-row="p1"]')).not.toBeNull();
    feed.dispose();
  });

  /**
   * Script the scroll box's geometry, which jsdom lays out not at all, and
   * clamp `scrollTop` into range on write the way a browser does.
   */
  function withGeometry(
    box: HTMLElement,
    init: { scrollHeight: number; clientHeight: number; scrollTop: number },
  ) {
    let clientHeight = init.clientHeight;
    let scrollTop = init.scrollTop;
    Object.defineProperties(box, {
      scrollHeight: { get: () => init.scrollHeight },
      clientHeight: { get: () => clientHeight },
      scrollTop: {
        get: () => scrollTop,
        set: (next: number) => {
          scrollTop = Math.max(
            0,
            Math.min(next, init.scrollHeight - clientHeight),
          );
        },
      },
    });
    return {
      loseHeight: (px: number) => {
        clientHeight -= px;
      },
      top: () => scrollTop,
    };
  }

  it("re-lands the tail when the docked footer takes height after the render", async () => {
    // Arrange — THE OCCLUSION. The mount must subscribe the scroll box's own
    // size, or a footer settling after the tail render leaves the last bubble
    // below the fold, clipped by the strip.
    const { scroll, host } = scrollHost();
    const geometry = withGeometry(scroll, {
      scrollHeight: 1000,
      clientHeight: 300,
      scrollTop: 700,
    });
    const h = harness({
      openFeed: (req) =>
        openSuccess(page([userPromptRow("p1", "hello")]), tokenFor(req)),
    });
    const feed = mountFeed(host, h.ctx, {
      renderers: stubRenderers(),
      scrollBox: scroll,
    });
    await settle();
    // Act — the footer appears and eats 48px of the scroll box.
    geometry.loseHeight(48);
    fireResize(scroll);
    // Assert
    expect(geometry.top()).toBe(748);
    feed.dispose();
  });

  it("stops observing the scroll box's size when the feed is disposed", async () => {
    // Arrange
    const { scroll, host } = scrollHost();
    const h = harness();
    const feed = mountFeed(host, h.ctx, {
      renderers: stubRenderers(),
      scrollBox: scroll,
    });
    await settle();
    // Act
    feed.dispose();
    // Assert — nothing watches it, so the next workspace mounts onto a clean
    // element rather than one a dead owner still re-parks.
    expect(() => fireResize(scroll)).toThrow(/no ResizeObserver/);
  });
});

describe("mountFeed: a bubble row re-pushed as another kind", () => {
  /** A root feed holding ROW, with a tail the test pushes on. */
  function withTail(row: FeedRow) {
    const { h, channel } = liveRootHarness({
      openFeed: (req) =>
        openSuccess(page(req.feed === undefined ? [row] : []), tokenFor(req)),
    });
    return { h, channel };
  }

  const KINDS: ReadonlyArray<[string, FeedRow]> = [
    ["a sync subagent", subagentRow("b1")],
    ["a detached subagent", subagentRow("b1", { detached: true })],
    ["a merge", mergeRow("b1")],
  ];

  it.each(KINDS)(
    "files %s that stopped being one as an unreadable frame",
    async (_n, row) => {
      // Arrange
      const { h, channel } = withTail(row);
      mount(h);
      await settle();
      // Act: the same id comes back as an ordinary response.
      channel.push(push(responseRow("b1")));
      await settle();
      // Assert
      expect(h.sink.reported).toEqual(["frameUndecodable"]);
    },
  );

  // A PLACEMENT MOVE IS NOT A KIND CHANGE, and the two must not be confused.
  // The daemon announces a background spawn as a SYNCHRONOUS `subagent` unit
  // and re-pushes the SAME row as `detached_subagent` the moment the vendor
  // answers `async_launched` ("daemon.feed.detached_subagent -- a subagent
  // bubble moved to its detached placement"). The bubble is deliberately kept
  // across that push, so its HEAD has to be chosen from the row in hand rather
  // than from the arm the bubble was first mounted with -- which it was, and
  // every detached spawn was refused with `frameUndecodable` and froze on the
  // state it was announced with. Caught by the G51 playbook.
  it("redraws the head when a spawn moves to its detached placement", async () => {
    // Arrange: the announcement, as a synchronous subagent unit.
    const { h, channel } = withTail(subagentRow("b1"));
    const { host } = mount(h);
    await settle();
    // Act: the SAME row, re-pushed in its detached placement and settled.
    channel.push(
      push(
        subagentRow("b1", {
          detached: true,
          settled: { endedAtMs: 5_000n, outcome: "succeeded" },
        }),
      ),
    );
    await settle();
    // Assert: nothing was refused, and the head moved with the row.
    expect(h.sink.reported).toEqual([]);
    expect(
      host
        .querySelector('[data-feed-row="b1"] .subagent-head')
        ?.getAttribute("data-state"),
    ).toBe("succeeded");
  });

  it("keeps the bubble across a placement move rather than rebuilding it", async () => {
    // Arrange
    const { h, channel } = withTail(subagentRow("b1"));
    const { host } = mount(h);
    await settle();
    const before = host.querySelector('[data-feed-row="b1"] .bubble-fold');
    // Act
    channel.push(push(subagentRow("b1", { detached: true })));
    await settle();
    // Assert: the same element, so an open sub-feed survives the move.
    expect(host.querySelector('[data-feed-row="b1"] .bubble-fold')).toBe(
      before,
    );
  });

  it.each(KINDS)(
    "keeps %s's drawn head rather than tearing the feed down",
    async (_n, row) => {
      // Arrange
      const { h, channel } = withTail(row);
      const { host } = mount(h);
      await settle();
      // Act
      channel.push(push(responseRow("b1")));
      await settle();
      // Assert: the bubble the reader was looking at is still there.
      expect(
        host.querySelector('[data-feed-row="b1"] .bubble-fold'),
      ).not.toBeNull();
    },
  );
});

describe("mountFeed: selectDetachedWork's harder answers", () => {
  it("answers false when the probe never reached the daemon", async () => {
    // Arrange: the root open succeeds, the reveal probe throws.
    const h = harness({
      openFeed: (req) => {
        if (req.feed !== undefined) throw new Error("gone");
        return openSuccess(page([]), tokenFor(req));
      },
    });
    const { feed } = mount(h);
    await settle();
    // Act / Assert
    expect(await feed.selectDetachedWork(feedId("deep"))).toBe(false);
  });

  it("answers false when the probe's own page could not be served", async () => {
    // Arrange: the probe answers an ERROR page, so there are no breadcrumbs.
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page([]), tokenFor(req))
          : openSuccess(
              create(FeedPageSchema, {
                result: {
                  case: "error",
                  value: {
                    headline: { text: "history has a gap", tone: "red" },
                    kind: {
                      case: "historyReplayTruncated",
                      value: { reason: "store closed" },
                    },
                  },
                },
              }),
              tokenFor(req),
            ),
    });
    const { feed } = mount(h);
    await settle();
    // Act / Assert
    expect(await feed.selectDetachedWork(feedId("deep"))).toBe(false);
  });

  it("answers false when a breadcrumb names a row that is no bubble", async () => {
    // Arrange: the crumb points at an ordinary response row on the root feed.
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page([responseRow("plain")]), tokenFor(req))
          : openSuccess(
              page([], {
                crumbs: [
                  create(FeedBreadcrumbSchema, {
                    target: feedId("plain"),
                    label: "p",
                  }),
                ],
              }),
              tokenFor(req),
            ),
    });
    const { feed } = mount(h);
    await settle();
    // Act / Assert
    expect(await feed.selectDetachedWork(feedId("deep"))).toBe(false);
  });

  it("does not search inside a bubble the reader has left closed", async () => {
    // Arrange: a collapsed bubble stands on the root feed; the target is not
    // drawn anywhere, so the probe must be made rather than answered locally.
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page([subagentRow("b1")]), tokenFor(req))
          : openSuccess(page([]), tokenFor(req)),
    });
    const { feed, h: used } = mount(h);
    await settle();
    // Act
    await feed.selectDetachedWork(feedId("deep"));
    await settle();
    // Assert
    expect(used.calls.openFeed.map((req) => req.feed?.value)).toEqual([
      undefined,
      "deep",
    ]);
  });
});

describe("mountFeed: the root open's harder answers", () => {
  it("paints nothing from an open the disposal overtook", async () => {
    // Arrange: the OpenFeed answer disposes the feed before it is painted.
    let feed: { dispose(): void } | null = null;
    const h = harness({
      openFeed: (req) => {
        feed?.dispose();
        return openSuccess(page([userPromptRow("p1", "hello")]), tokenFor(req));
      },
    });
    const { scroll, host } = scrollHost();
    // Act
    feed = mountFeed(host, h.ctx, {
      renderers: stubRenderers(),
      scrollBox: scroll,
    });
    await settle();
    // Assert
    expect(host.querySelector('[data-feed-row="p1"]')).toBeNull();
  });

  it("opens no tail when the daemon says it has not adopted the workspace yet", async () => {
    // Arrange: a refusal carrying its typed cause.
    const h = harness({
      openFeed: () =>
        create(OpenFeedResponseSchema, {
          result: {
            case: "error",
            value: { cause: { case: "notYetAdopted", value: {} } },
          },
        }),
    });
    const { h: used } = mount(h);
    await settle();
    // Assert
    expect(used.calls.watchFeed).toHaveLength(0);
  });
});

describe("mountFeed: a reveal asked before the root feed's first page", () => {
  /**
   * A feed whose ROOT open waits on the returned gate, as a page the daemon
   * handed a reveal on attaching waits on its own OpenFeed. A probe (any open
   * naming a feed) answers a root row's page: no crumbs.
   */
  function gatedRoot(root: (req: OpenFeedRequest) => OpenFeedResponse) {
    let release!: () => void;
    const gate = new Promise<void>((resolve) => {
      release = resolve;
    });
    const h = harness({
      openFeed: async (req) => {
        if (req.feed !== undefined) return openSuccess(page([]), tokenFor(req));
        await gate;
        return root(req);
      },
    });
    return { h, release };
  }

  it("reveals a root row the first page draws", async () => {
    // Arrange: the merge head row is on the first page, still unanswered.
    const { h, release } = gatedRoot((req) => openSuccess(page([responseRow("m1")]), tokenFor(req)));
    const { feed } = mount(h);
    // Act: the relay delivers the held reveal before the page answers.
    const revealed = feed.revealRow(feedId("m1"));
    await settle();
    release();
    await settle();
    // Assert
    expect(await revealed).toBe(true);
  });

  it("asks the daemon nothing about the row until the first page is drawn", async () => {
    // Arrange
    const { h, release } = gatedRoot((req) => openSuccess(page([responseRow("m1")]), tokenFor(req)));
    const { feed } = mount(h);
    // Act
    const revealed = feed.revealRow(feedId("m1"));
    await settle();
    // Assert: only the root open was asked, and the row was drawn without a probe.
    expect(h.calls.openFeed.filter((req) => req.feed !== undefined)).toHaveLength(0);
    release();
    await settle();
    await revealed;
    expect(h.calls.openFeed.filter((req) => req.feed !== undefined)).toHaveLength(0);
  });

  it("answers false once the root open is refused", async () => {
    // Arrange
    const { h, release } = gatedRoot(() =>
      create(OpenFeedResponseSchema, {
        result: { case: "error", value: { cause: { case: "notYetAdopted", value: {} } } },
      }),
    );
    const { feed } = mount(h);
    // Act
    const revealed = feed.revealRow(feedId("m1"));
    release();
    await settle();
    // Assert
    expect(await revealed).toBe(false);
  });

  it("answers false when the feed is disposed before its first page", async () => {
    // Arrange
    const { h } = gatedRoot((req) => openSuccess(page([responseRow("m1")]), tokenFor(req)));
    const { feed } = mount(h);
    // Act
    const revealed = feed.revealRow(feedId("m1"));
    await settle();
    feed.dispose();
    await settle();
    // Assert
    expect(await revealed).toBe(false);
  });
});

describe("mountFeed: a walk whose container will not open", () => {
  it("answers false when a breadcrumb's bubble refuses to expand", async () => {
    // Arrange: the crumb names a real bubble whose own sub-feed is refused.
    const h = harness({
      openFeed: (req) => {
        if (req.feed === undefined)
          return openSuccess(page([subagentRow("b1")]), tokenFor(req));
        if (req.feed.value === "b1") {
          return create(OpenFeedResponseSchema, {
            result: { case: "error", value: {} },
          });
        }
        return openSuccess(
          page([], {
            crumbs: [
              create(FeedBreadcrumbSchema, {
                target: feedId("b1"),
                label: "Explore",
              }),
            ],
          }),
          tokenFor(req),
        );
      },
    });
    const { feed } = mount(h);
    await settle();
    // Act / Assert
    expect(await feed.selectDetachedWork(feedId("deep"))).toBe(false);
  });
});

describe("mountFeed: disposal is once", () => {
  it("cancels the root watch exactly once, however often dispose is called", async () => {
    // Arrange
    const { h, channel } = liveRootHarness();
    const { feed, host } = mount(h);
    await settle();
    // Act
    feed.dispose();
    feed.dispose();
    channel.push(push(responseRow("late")));
    await settle();
    // Assert: the second call is inert and nothing reopened.
    expect([
      host.querySelector('[data-feed-row="late"]'),
      h.calls.watchFeed.length,
    ]).toEqual([null, 1]);
  });
});

describe("mountFeed and the client's link verdict", () => {
  afterEach(() => {
    clearClientFailures();
  });

  it("reports the root feed's OpenFeed being REFUSED as a feed that is not tailing", async () => {
    // Arrange: the daemon answers, and refuses. The link is plainly up, so the
    // verdict must not name an unreachable daemon (the audit's N3 row 14).
    const h = harness({
      openFeed: () =>
        create(OpenFeedResponseSchema, {
          result: {
            case: "error",
            value: { cause: { case: "feedUndecodable", value: {} } },
          },
        }),
    });
    const published: Array<string | null> = [];
    const stop = onClientVerdict((verdict) =>
      published.push(verdict?.activity ?? null),
    );
    // Act
    mount(h);
    await settle();
    stop();
    // Assert: the refusal is reported. The retry loop's own ending verdict
    // follows it in the same tick, because a generator that returned is an
    // ending the loop cannot tell from a dead link -- see the judgement row
    // "the feed's refusal verdict is superseded by the tail's ending".
    expect(published).toContain(
      "the daemon refused to open the workspace's root feed",
    );
  });

  it("records a workspace handed to the successor as a planned move, at info", async () => {
    // Arrange: a deploy's handover answers the root feed's open this way for
    // every page it moves (owner ruling, 2026-10-22).
    const capture = captureLogRecords();
    const h = harness({
      openFeed: () =>
        create(OpenFeedResponseSchema, {
          result: { case: "error", value: { cause: { case: "transferringAway", value: { address: "127.0.0.1:1" } } } },
        }),
    });

    // Act
    mount(h);
    await settle();

    // Assert
    const record = await forwardedRecord(capture, "feed.root-open-refused");
    expect([record.level.case, record.context?.["arm"]]).toEqual(["info", "transferringAway"]);
  });

  it("records any other refusal of the root feed at error", async () => {
    // Arrange
    const capture = captureLogRecords();
    const h = harness({
      openFeed: () =>
        create(OpenFeedResponseSchema, {
          result: { case: "error", value: { cause: { case: "feedUndecodable", value: {} } } },
        }),
    });

    // Act
    mount(h);
    await settle();

    // Assert
    const record = await forwardedRecord(capture, "feed.root-open-refused");
    expect([record.level.case, record.context?.["arm"]]).toEqual(["error", "feedUndecodable"]);
  });

  it("reports a reveal probe that never reached the daemon as a transport failure", async () => {
    const h = harness({
      openFeed: (req) => {
        if (req.feed !== undefined) throw new Error("gone");
        return openSuccess(page([]), tokenFor(req));
      },
    });
    const { feed } = mount(h);
    await settle();
    await feed.selectDetachedWork(feedId("deep"));
    expect(standingClientFailure()?.activity).toBe(
      "OpenFeed (the feed's reveal probe) could not reach the daemon",
    );
  });

  it("reports a reveal probe the daemon REFUSED as a feed that is not tailing", async () => {
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page([]), tokenFor(req))
          : create(OpenFeedResponseSchema, {
              result: { case: "error", value: {} },
            }),
    });
    const { feed } = mount(h);
    await settle();
    await feed.selectDetachedWork(feedId("shell"));
    expect(standingClientFailure()).toEqual({
      kind: "feed_not_tailing",
      substatus: "feed not tailing",
      activity: "the daemon refused the feed's reveal probe",
    });
  });
});

describe("mountFeed: a card toggle re-measures the titles it owns", () => {
  /** A `.tool-fold` card in the mounted feed, holding one overflowing title. */
  function cardWithTitle(host: HTMLElement): {
    card: HTMLElement;
    title: HTMLElement;
  } {
    const card = document.createElement("div");
    card.className = "tool-card tool-fold";
    const title = document.createElement("pre");
    title.className = "cmd bash-input";
    card.append(foldTitle(title, "card", pagedRowContext()));
    const row = document.createElement("article");
    row.setAttribute("data-feed-row", "row-1");
    row.append(card);
    host.append(row);
    Object.defineProperty(title, "clientHeight", {
      configurable: true,
      value: 40,
    });
    Object.defineProperty(title, "scrollHeight", {
      configurable: true,
      value: 120,
    });
    return { card, title };
  }

  it("drops the title's has-more when a click expands its card", async () => {
    // Arrange
    const { feed, host } = mount();
    await settle();
    const { card, title } = cardWithTitle(host);
    title.classList.add(HAS_MORE_CLASS);

    // Act
    card.dispatchEvent(new MouseEvent("click", { bubbles: true }));

    // Assert
    expect(title.classList.contains(HAS_MORE_CLASS)).toBe(false);
    feed.dispose();
  });

  it("restores the title's has-more when a click collapses its card", async () => {
    // Arrange — an expanded card whose title is lifted.
    const { feed, host } = mount();
    await settle();
    const { card, title } = cardWithTitle(host);
    card.dispatchEvent(new MouseEvent("click", { bubbles: true }));

    // Act
    card.dispatchEvent(new MouseEvent("click", { bubbles: true }));

    // Assert
    expect(title.classList.contains(HAS_MORE_CLASS)).toBe(true);
    feed.dispose();
  });
});

describe("mountFeed: the reader's click never moves the feed", () => {
  /** The reader wheeled away from the tail, so no follow stands. */
  function readerAwayFromTail(scroll: HTMLElement): void {
    scroll.dispatchEvent(new Event("wheel"));
    scroll.dispatchEvent(new Event("scroll"));
  }

  /** A feed row hung in HOST, laid out at TOP and 100px tall. */
  function rowAt(host: HTMLElement, top: number, id = "row-1"): HTMLElement {
    const row = document.createElement("article");
    row.setAttribute("data-feed-row", id);
    row.getBoundingClientRect = domRect(top, 100);
    host.append(row);
    return row;
  }

  /** A capped `.bubble > .bubble-scroll` hung in ROW. */
  function bubbleIn(row: HTMLElement): HTMLElement {
    const bubble = document.createElement("div");
    bubble.className = "bubble";
    bubble.dataset.role = "response";
    const box = bubbleBox(createBubbleBody(), true);
    bubble.append(box);
    row.append(bubble);
    return box;
  }

  /** A tool card, its own fold, hung in ROW. */
  function toolCardIn(row: HTMLElement): HTMLElement {
    const card = document.createElement("div");
    card.className = "tool-card tool-fold";
    row.append(card);
    return card;
  }

  /** A mounted feed whose scroll box is scripted at 100 of 2000 under a 300px viewport. */
  async function scripted(opts: { away: boolean; clickZones?: readonly HTMLElement[] }) {
    const { feed, host } = mount(harness(), opts.clickZones);
    await settle();
    const scroll = host.parentElement as HTMLElement;
    scriptFeedBox(scroll);
    if (opts.away) readerAwayFromTail(scroll);
    return { feed, host, scroll };
  }

  it("moves nothing when a click expands a bubble", async () => {
    // Arrange -- the row hangs 500..600, where centering would have moved to 500.
    const { feed, host, scroll } = await scripted({ away: true });
    const box = bubbleIn(rowAt(host, 500));
    // Act
    box.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    // Assert
    expect([box.classList.contains("expanded"), scroll.scrollTop]).toEqual([true, 100]);
    feed.dispose();
  });

  it("moves nothing when a click expands a bubble under a standing follow", async () => {
    // Arrange -- the follow the first paint latched stands.
    const { feed, host, scroll } = await scripted({ away: false });
    const box = bubbleIn(rowAt(host, 500));
    // Act
    box.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    // Assert -- not parked at the tail (2000).
    expect(scroll.scrollTop).toBe(100);
    feed.dispose();
  });

  it("moves nothing when a click expands a tool card", async () => {
    // Arrange
    const { feed, host, scroll } = await scripted({ away: true });
    const card = toolCardIn(rowAt(host, 500));
    // Act
    card.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    // Assert
    expect([card.classList.contains("expanded"), scroll.scrollTop]).toEqual([true, 100]);
    feed.dispose();
  });

  it("moves nothing when a click collapses a bubble", async () => {
    // Arrange
    const { feed, host, scroll } = await scripted({ away: true });
    const box = bubbleIn(rowAt(host, 500));
    box.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    scroll.scrollTop = 250;
    // Act
    box.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    // Assert
    expect([box.classList.contains("expanded"), scroll.scrollTop]).toEqual([false, 250]);
    feed.dispose();
  });

  it("holds the view on a click on a card's control, which toggles nothing", async () => {
    // Arrange -- a question's option, a permission's answer: a control in a card.
    const { feed, host } = await scripted({ away: false });
    const card = toolCardIn(rowAt(host, 500));
    const option = createControl();
    card.append(option);
    const capture = captureLogRecords("debug");
    // Act
    option.click();
    // Assert
    const record = await forwardedRecord(capture, "scroll.click-held");
    expect([card.classList.contains("expanded"), record.context]).toMatchObject([false, { by: "click", at: 100 }]);
    feed.dispose();
  });

  it("holds the view on a click in a click zone outside the scroll box", async () => {
    // Arrange -- the docked gate's choice is drawn outside the box.
    const dock = document.createElement("div");
    const choice = createControl();
    dock.append(choice);
    document.body.append(dock);
    const { feed } = await scripted({ away: false, clickZones: [dock] });
    const capture = captureLogRecords("debug");
    // Act
    choice.click();
    // Assert
    const record = await forwardedRecord(capture, "scroll.click-held");
    expect(record.context).toMatchObject({ by: "click", at: 100, row: "none" });
    feed.dispose();
    dock.remove();
  });

  it("draws the jump-to-tail control into its slot, and removes it once disposed", () => {
    // Arrange
    const slot = document.createElement("div");
    const { scroll, host } = scrollHost();
    const feed = mountFeed(host, harness().ctx, { renderers: stubRenderers(), scrollBox: scroll, jumpSlot: slot });
    const drawn = slot.querySelectorAll(`.${JUMP_TO_TAIL_CLASS}`).length;
    // Act
    feed.dispose();
    // Assert
    expect([drawn, slot.childElementCount]).toEqual([1, 0]);
  });

  it("stops holding the view on clicks in the box or a click zone once disposed", async () => {
    // Arrange
    const dock = document.createElement("div");
    document.body.append(dock);
    const { feed, host } = await scripted({ away: false, clickZones: [dock] });
    const inner = document.createElement("div");
    rowAt(host, 500).append(inner);
    feed.dispose();
    const capture = captureLogRecords("debug");
    // Act
    inner.click();
    dock.click();
    // Assert
    await settle();
    expect(capture.sent.filter((r) => r.operation === "scroll.click-held")).toEqual([]);
    dock.remove();
  });
});

describe("createFeedTail", () => {
  afterEach(() => {
    document.body.replaceChildren();
  });

  /**
   * The page's scroll zone: a 300px viewport over 1000px of the feed's rows,
   * scrolled to SCROLLTOP, one row at TOP.
   */
  function zone(top: number, scrollTop = 700) {
    const box = document.createElement("div");
    Object.defineProperties(box, {
      scrollHeight: { configurable: true, get: () => 1000 },
      clientHeight: { configurable: true, get: () => 300 },
      scrollTop: { configurable: true, writable: true, value: scrollTop },
    });
    const host = document.createElement("main");
    const row = document.createElement("div");
    row.className = "feed-item";
    row.setAttribute("data-feed-row", "r1");
    host.append(row);
    box.append(host);
    document.body.append(box);
    box.getBoundingClientRect = domRect(0, 300);
    row.getBoundingClientRect = domRect(top, 50);
    return { box, host };
  }

  it("hangs the box's scroll floor as its last child", () => {
    // Arrange
    const { box, host } = zone(100);
    // Act
    createFeedTail(box, host);
    // Assert
    expect(box.lastElementChild?.className).toBe(SCROLL_FLOOR_CLASS);
  });

  it("latches the follow when the view stands at the tail", () => {
    // Arrange
    const { box, host } = zone(100);
    const tail = createFeedTail(box, host);
    // Act
    tail.onScroll();
    // Assert
    expect(tail.isFollowing()).toBe(true);
  });

  it("does not latch the follow when the view stands above the tail, the latest entry in view", () => {
    // Arrange — 50px above the tail (700), beyond PIN_PX (owner ruling,
    // 2026-11-20: seeing the latest entry no longer latches).
    const { box, host } = zone(100, 650);
    const tail = createFeedTail(box, host);
    // Act
    tail.onScroll();
    // Assert
    expect(tail.isFollowing()).toBe(false);
  });
});

describe("latestEntry", () => {
  /** Build a scroll zone from MARKUP, the way index.html lays out the feed and the tray. */
  function zone(markup: string): HTMLElement {
    const box = document.createElement("div");
    box.innerHTML = markup;
    return box;
  }

  it("answers nothing for a zone with nothing drawn", () => {
    // Arrange
    const box = zone(
      '<main id="feed"></main><section id="hold-tray"></section>',
    );
    // Act + Assert
    expect(latestEntry(box)).toBeNull();
  });

  it("answers the last root row when nothing is held", () => {
    // Arrange
    const box = zone(
      '<main id="feed"><article data-feed-row="r1"></article><article data-feed-row="r2"></article></main>' +
        '<section id="hold-tray"></section>',
    );
    // Act + Assert
    expect(latestEntry(box)?.getAttribute("data-feed-row")).toBe("r2");
  });

  it("answers the bubble row, not the last row of its nested sub-feed", () => {
    // Arrange
    const box = zone(
      '<main id="feed"><article data-feed-row="r1"></article>' +
        '<article data-feed-row="bubble"><div><article data-feed-row="inner"></article></div></article></main>',
    );
    // Act + Assert
    expect(latestEntry(box)?.getAttribute("data-feed-row")).toBe("bubble");
  });

  it("answers a tool group's bubble for a last row drawn as one of its tabs", () => {
    // Arrange
    const box = zone(
      '<main id="feed"><div class="feed-group" id="group">' +
        '<article data-feed-row="t1"></article><article data-feed-row="t2" hidden></article></div></main>',
    );
    // Act + Assert
    expect(latestEntry(box)?.id).toBe("group");
  });

  it("answers the last held entry when the held section holds something", () => {
    // Arrange
    const box = zone(
      '<main id="feed"><article data-feed-row="r1"></article></main>' +
        '<section id="hold-tray"><div class="held-section"><div class="held-section-items">' +
        '<article data-held-turn="t1"></article><article data-held-turn="t2"></article></div></div></section>',
    );
    // Act + Assert
    expect(latestEntry(box)?.getAttribute("data-held-turn")).toBe("t2");
  });
});

describe("mountFeed: the latest-visible latch", () => {
  /**
   * A mounted root feed in a 300px viewport over 2000px of content, with the
   * hold tray after the feed holding HELD cards (none when 0). The first paint
   * parks at the tail; the reader then wheels up to 100, which ends that
   * follow, with nothing yet laid out where they land.
   */
  async function mounted(held: number) {
    const { h, channel } = liveRootHarness({
      openFeed: (req) => openSuccess(page([responseRow("r1")]), tokenFor(req)),
    });
    const scroll = document.createElement("div");
    const host = document.createElement("div");
    const tray = document.createElement("section");
    const cards = Array.from(
      { length: held },
      (_, i) => `<article data-held-turn="t${i}"></article>`,
    );
    tray.innerHTML =
      held === 0
        ? ""
        : `<div class="held-section"><div class="held-section-items">${cards.join("")}</div></div>`;
    scroll.append(host, tray);
    document.body.replaceChildren(scroll);
    scriptFeedBox(scroll);
    const feed = mountFeed(host, h.ctx, {
      renderers: stubRenderers(),
      scrollBox: scroll,
    });
    await settle();
    scroll.dispatchEvent(new Event("wheel"));
    scroll.scrollTop = 100;
    scroll.dispatchEvent(new Event("scroll"));
    const place = (el: Element | null, at: number): void => {
      if (!(el instanceof HTMLElement))
        throw new Error("the entry is not drawn");
      el.getBoundingClientRect = domRect(at, 100);
    };
    return { feed, host, tray, scroll, channel, place };
  }

  it("leaves the reader above the tail where they are after a scroll brings the last row into view", async () => {
    // Arrange
    const m = await mounted(0);
    m.place(m.host.querySelector('[data-feed-row="r1"]'), 250);
    m.scroll.dispatchEvent(new Event("scroll"));
    // Act
    m.channel.push(push(responseRow("r2")));
    await settle();
    // Assert
    expect(m.scroll.scrollTop).toBe(100);
    m.feed.dispose();
  });

  it("keeps the tail after the reader scrolls down to it with the last row in view", async () => {
    // Arrange
    const m = await mounted(0);
    m.place(m.host.querySelector('[data-feed-row="r1"]'), 250);
    m.scroll.dispatchEvent(new Event("wheel"));
    m.scroll.scrollTop = 1700;
    m.scroll.dispatchEvent(new Event("scroll"));
    // Act
    m.channel.push(push(responseRow("r2")));
    await settle();
    // Assert
    expect(m.scroll.scrollTop).toBe(2000);
    m.feed.dispose();
  });

  it("leaves the reader where they are while the last row is out of view", async () => {
    // Arrange
    const m = await mounted(0);
    m.place(m.host.querySelector('[data-feed-row="r1"]'), 300);
    m.scroll.dispatchEvent(new Event("scroll"));
    // Act
    m.channel.push(push(responseRow("r2")));
    await settle();
    // Assert
    expect(m.scroll.scrollTop).toBe(100);
    m.feed.dispose();
  });

  it("leaves the reader above the tail where they are with a held prompt in view", async () => {
    // Arrange
    const m = await mounted(1);
    m.place(m.host.querySelector('[data-feed-row="r1"]'), -200);
    m.place(m.tray.querySelector('[data-held-turn="t0"]'), 150);
    m.scroll.dispatchEvent(new Event("scroll"));
    // Act
    m.channel.push(push(responseRow("r2")));
    await settle();
    // Assert
    expect(m.scroll.scrollTop).toBe(100);
    m.feed.dispose();
  });

  it("latches on a held prompt in view once the reader scrolls down to the tail", async () => {
    // Arrange
    const m = await mounted(1);
    m.place(m.host.querySelector('[data-feed-row="r1"]'), -200);
    m.place(m.tray.querySelector('[data-held-turn="t0"]'), 150);
    m.scroll.dispatchEvent(new Event("wheel"));
    m.scroll.scrollTop = 1700;
    m.scroll.dispatchEvent(new Event("scroll"));
    // Act
    m.channel.push(push(responseRow("r2")));
    await settle();
    // Assert
    expect(m.scroll.scrollTop).toBe(2000);
    m.feed.dispose();
  });

  it("does not latch on a visible last row while the last held prompt is below the fold", async () => {
    // Arrange
    const m = await mounted(2);
    m.place(m.host.querySelector('[data-feed-row="r1"]'), 50);
    m.place(m.tray.querySelector('[data-held-turn="t0"]'), 200);
    m.place(m.tray.querySelector('[data-held-turn="t1"]'), 300);
    m.scroll.dispatchEvent(new Event("scroll"));
    // Act
    m.channel.push(push(responseRow("r2")));
    await settle();
    // Assert
    expect(m.scroll.scrollTop).toBe(100);
    m.feed.dispose();
  });
});

describe("mountFeed: a click on the feed background ends the selection", () => {
  /**
   * A mounted root feed in a 300px viewport over HEIGHT px of content, with r1
   * drawn and the reader wheeled up to 100, and then r1 selected on the live
   * tail — the reply selection holding the follow off.
   */
  async function selected() {
    const { h, channel } = liveRootHarness({
      openFeed: (req) => openSuccess(page([responseRow("r1")]), tokenFor(req)),
    });
    const { scroll, host } = scrollHost();
    const geometry = { top: 100, height: 2000 };
    Object.defineProperties(scroll, {
      scrollHeight: { get: () => geometry.height },
      clientHeight: { get: () => 300 },
      scrollTop: {
        get: () => geometry.top,
        set: (next: number) => {
          geometry.top = next;
        },
      },
    });
    const feed = mountFeed(host, h.ctx, {
      renderers: stubRenderers(),
      scrollBox: scroll,
    });
    await settle();
    scroll.dispatchEvent(new Event("wheel"));
    geometry.top = 100;
    scroll.dispatchEvent(new Event("scroll"));
    channel.push(pushSelection({ response: "r1" }));
    await settle();
    return { feed, h, host, scroll, channel, geometry };
  }

  const clickBackground = (host: HTMLElement): void => {
    host.dispatchEvent(new MouseEvent("click", { bubbles: true }));
  };

  it("sends the daemon the clear", async () => {
    // Arrange
    const m = await selected();
    // Act
    clickBackground(m.host);
    await settle();
    // Assert
    expect(m.h.calls.selectFeedRow.map((r) => r.move.case)).toEqual(["clear"]);
    m.feed.dispose();
  });

  it("clears nothing locally before the daemon's push", async () => {
    // Arrange — selecting r1 centered it; the click must move nothing from there.
    const m = await selected();
    const centered = m.scroll.scrollTop;
    // Act
    clickBackground(m.host);
    await settle();
    // Assert
    expect([
      m.host
        .querySelector('[data-feed-row="r1"]')
        ?.getAttribute(SELECTED_ROW_ATTRIBUTE),
      m.scroll.scrollTop,
    ]).toEqual(["response", centered]);
    m.feed.dispose();
  });

  it("leaves the view where it stands on the daemon's cleared push", async () => {
    // Arrange — owner ruling, 2026-11-20: a dismissal no longer returns to
    // the tail.
    const m = await selected();
    const before = m.scroll.scrollTop;
    clickBackground(m.host);
    await settle();
    // Act
    m.channel.push(pushSelection({ none: "returnToTail" }));
    await settle();
    // Assert
    expect(m.scroll.scrollTop).toBe(before);
    m.feed.dispose();
  });

  it("does not pull a reader above the tail down to later content after the daemon's cleared push", async () => {
    // Arrange
    const m = await selected();
    const before = m.scroll.scrollTop;
    clickBackground(m.host);
    await settle();
    m.channel.push(pushSelection({ none: "returnToTail" }));
    await settle();
    // Act
    m.geometry.height = 2400;
    m.channel.push(push(responseRow("r2")));
    await settle();
    // Assert
    expect(m.scroll.scrollTop).toBe(before);
    m.feed.dispose();
  });

  it("sends nothing once the selection has cleared", async () => {
    // Arrange
    const m = await selected();
    m.channel.push(pushSelection({ none: "returnToTail" }));
    await settle();
    // Act
    clickBackground(m.host);
    await settle();
    // Assert
    expect(m.h.calls.selectFeedRow).toEqual([]);
    m.feed.dispose();
  });

  it("sends nothing once the feed is disposed", async () => {
    // Arrange
    const m = await selected();
    m.feed.dispose();
    // Act
    clickBackground(m.host);
    await settle();
    // Assert
    expect(m.h.calls.selectFeedRow).toEqual([]);
  });
});

describe("mountFeed: the selected row leaving the viewport ends the selection", () => {
  /** A mounted root feed with r1 and r2 drawn on a live tail. */
  async function mounted() {
    const { h, channel } = liveRootHarness({
      openFeed: (req) =>
        openSuccess(
          page([responseRow("r1"), responseRow("r2")]),
          tokenFor(req),
        ),
    });
    const { scroll, host } = scrollHost();
    const geometry = { top: 0 };
    Object.defineProperties(scroll, {
      scrollHeight: { get: () => 2000 },
      clientHeight: { get: () => 300 },
      scrollTop: {
        get: () => geometry.top,
        set: (next: number) => {
          geometry.top = next;
        },
      },
    });
    const feed = mountFeed(host, h.ctx, {
      renderers: stubRenderers(),
      scrollBox: scroll,
    });
    await settle();
    const row = (id: string): HTMLElement => {
      const el = host.querySelector<HTMLElement>(`[data-feed-row="${id}"]`);
      if (el === null) throw new Error(`no row ${id}`);
      return el;
    };
    return { feed, h, host, scroll, channel, row };
  }

  it("tells the daemon once the selected row it saw has left the viewport", async () => {
    // Arrange
    const m = await mounted();
    m.channel.push(pushSelection({ response: "r1" }));
    await settle();
    fireIntersection(m.row("r1"), true);
    // Act
    fireIntersection(m.row("r1"), false);
    await settle();
    // Assert
    expect(
      m.h.calls.selectFeedRow.map((r) =>
        r.move.case === "leftView" ? r.move.value.row?.value : r.move.case,
      ),
    ).toEqual(["r1"]);
    m.feed.dispose();
  });

  it("leaves the viewport where it is on the daemon's stay push", async () => {
    // Arrange
    const m = await mounted();
    m.channel.push(pushSelection({ response: "r1" }));
    await settle();
    m.scroll.scrollTop = 37;
    // Act
    m.channel.push(pushSelection({ none: "stay" }));
    await settle();
    // Assert
    expect([
      m.scroll.scrollTop,
      m.row("r1").hasAttribute(SELECTED_ROW_ATTRIBUTE),
    ]).toEqual([37, false]);
    m.feed.dispose();
  });
});

describe.each([
  ["a thinking bubble", thinkingRow],
  ["an interim response", interimRow],
] as const)("mountFeed: a click on %s only expands it", (_kind, rowOfKind) => {
  /** A mounted root feed drawing the real bubble k1 of the kind and a response r1. */
  async function mounted() {
    const { h, channel } = liveRootHarness({
      openFeed: (req) =>
        openSuccess(page([rowOfKind("k1"), responseRow("r1")]), tokenFor(req)),
    });
    const { scroll, host } = scrollHost();
    const feed = mountFeed(host, h.ctx, {
      renderers: stubRenderers({ response: drawFeedResponse }),
      scrollBox: scroll,
    });
    await settle();
    const row = (id: string): HTMLElement => {
      const el = host.querySelector<HTMLElement>(`[data-feed-row="${id}"]`);
      if (el === null) throw new Error(`no row ${id}`);
      return el;
    };
    const box = (): HTMLElement => {
      const el = row("k1").querySelector<HTMLElement>(".bubble > .bubble-scroll");
      if (el === null) throw new Error("the bubble drew no capped box");
      return el;
    };
    const click = async (): Promise<void> => {
      box().querySelector<HTMLElement>(".bubble-body")?.dispatchEvent(new MouseEvent("click", { bubbles: true }));
      await settle();
    };
    return { feed, h, channel, row, box, click };
  }

  it("expands the bubble", async () => {
    // Arrange
    const m = await mounted();
    // Act
    await m.click();
    // Assert
    expect(m.box().classList.contains("expanded")).toBe(true);
    m.feed.dispose();
  });

  it("collapses the bubble on a second click", async () => {
    // Arrange
    const m = await mounted();
    await m.click();
    // Act
    await m.click();
    // Assert
    expect(m.box().classList.contains("expanded")).toBe(false);
    m.feed.dispose();
  });

  it("asks the daemon to select nothing", async () => {
    // Arrange
    const m = await mounted();
    // Act
    await m.click();
    // Assert
    expect(m.h.calls.selectFeedRow).toEqual([]);
    m.feed.dispose();
  });

  it("marks the bubble neither selected nor as the selected entry", async () => {
    // Arrange
    const m = await mounted();
    // Act
    await m.click();
    // Assert
    const bubble = m.row("k1").querySelector(".bubble");
    expect([
      m.row("k1").hasAttribute(SELECTED_ROW_ATTRIBUTE),
      bubble?.classList.contains(SELECTED_ENTRY_CLASS),
    ]).toEqual([false, false]);
    m.feed.dispose();
  });

  it("asks the daemon to clear a selection on another row, since the click is outside it", async () => {
    // Arrange
    const m = await mounted();
    m.channel.push(pushSelection({ response: "r1" }));
    await settle();
    // Act
    await m.click();
    // Assert
    expect([
      m.row("r1").getAttribute(SELECTED_ROW_ATTRIBUTE),
      m.h.calls.selectFeedRow.map((r) => r.move.case),
    ]).toEqual(["response", ["clear"]]);
    m.feed.dispose();
  });

  it("collapses the bubble once it is scrolled wholly out of view", async () => {
    // Arrange
    const m = await mounted();
    await m.click();
    fireIntersection(m.row("k1"), true);
    // Act
    fireIntersection(m.row("k1"), false);
    // Assert
    expect(m.box().classList.contains("expanded")).toBe(false);
    m.feed.dispose();
  });

  it("keeps the bubble open while any part of it is in view", async () => {
    // Arrange
    const m = await mounted();
    await m.click();
    // Act
    fireIntersection(m.row("k1"), true);
    // Assert
    expect(m.box().classList.contains("expanded")).toBe(true);
    m.feed.dispose();
  });

  it("stops watching the bubble once a click closes it", async () => {
    // Arrange
    const m = await mounted();
    await m.click();
    // Act
    await m.click();
    // Assert
    expect(intersectionObservers().some((r) => r.targets.has(m.row("k1")))).toBe(false);
    m.feed.dispose();
  });

  it("records the collapse under the ownClick cause", async () => {
    // Arrange
    const capture = captureLogRecords();
    const m = await mounted();
    await m.click();
    fireIntersection(m.row("k1"), true);
    // Act
    fireIntersection(m.row("k1"), false);
    // Assert
    const record = await forwardedRecord(capture, "feed.out-of-view-collapse");
    expect([record.context?.row, record.context?.cause]).toEqual(["k1", "ownClick"]);
    m.feed.dispose();
  });

  it("does not watch a response bubble's box, which the selection owns", async () => {
    // Arrange
    const m = await mounted();
    const responseBody = m.row("r1").querySelector<HTMLElement>(".bubble-body");
    // Act
    responseBody?.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    await settle();
    // Assert
    expect(intersectionObservers().some((r) => r.targets.has(m.row("r1")))).toBe(false);
    m.feed.dispose();
  });
});

/**
 * THE READER'S MERGE BUBBLE FOLD IS THE DAEMON'S TO KEEP (owner ruling,
 * 2026-10-08). The scripted daemon records each `FoldMergeBubble` on the
 * merge row's head and serves that head on every later `OpenFeed`, as the
 * real daemon's durable row does, so a fresh mount is a full page reload.
 */
describe("mountFeed: the reader's merge bubble fold", () => {
  /** A daemon holding one merge bubble (m1) whose recorded fold starts FOLDED. */
  function recordingDaemon(folded = true): { h: Harness; folded: () => boolean } {
    let stored = folded;
    const h = harness({
      openFeed: (req) =>
        req.feed === undefined
          ? openSuccess(page([responseRow("r0"), mergeRow("m1", stored)]), tokenFor(req))
          : openSuccess(page([]), tokenFor(req)),
      foldMergeBubble: (req) => {
        stored = req.fold.case === "close";
        return create(FoldMergeBubbleResponseSchema, { result: { case: "success", value: {} } });
      },
    });
    return { h, folded: () => stored };
  }

  /** The merge row's element in HOST. */
  function mergeRowIn(host: HTMLElement): HTMLElement {
    const el = host.querySelector<HTMLElement>('[data-feed-row="m1"]');
    if (el === null) throw new Error("the merge row is not drawn");
    return el;
  }

  /** Click the merge bubble's head in HOST, as the reader does. */
  async function clickHead(host: HTMLElement): Promise<void> {
    mergeRowIn(host).querySelector<HTMLElement>(".bubble-head")?.click();
    await settle();
  }

  it("records the reader's open on the merge bubble's head row", async () => {
    // Arrange
    const d = recordingDaemon();
    const { feed, host } = mount(d.h);
    await settle();
    // Act
    await clickHead(host);
    // Assert
    const sent = d.h.calls.foldMergeBubble[0];
    expect([sent?.row?.value, sent?.fold.case]).toEqual(["m1", "open"]);
    feed.dispose();
  });

  it("records the reader's close on the merge bubble's head row", async () => {
    // Arrange
    const d = recordingDaemon(false);
    const { feed, host } = mount(d.h);
    await settle();
    // Act
    await clickHead(host);
    // Assert
    const sent = d.h.calls.foldMergeBubble[0];
    expect([sent?.row?.value, sent?.fold.case]).toEqual(["m1", "close"]);
    feed.dispose();
  });

  it("records nothing for a merge bubble the daemon's fold opened", async () => {
    // Arrange
    const d = recordingDaemon(false);
    // Act
    const { feed } = mount(d.h);
    await settle();
    // Assert
    expect(d.h.calls.foldMergeBubble).toEqual([]);
    feed.dispose();
  });

  it("draws a merge bubble the reader opened open after a full reload", async () => {
    // Arrange
    const d = recordingDaemon();
    const first = mount(d.h);
    await settle();
    await clickHead(first.host);
    first.feed.dispose();
    // Act
    const reloaded = mount(d.h);
    await settle();
    // Assert
    expect(mergeRowIn(reloaded.host).getAttribute("data-expanded")).toBe("true");
    reloaded.feed.dispose();
  });

  it("draws a merge bubble the reader closed closed after a full reload", async () => {
    // Arrange
    const d = recordingDaemon(false);
    const first = mount(d.h);
    await settle();
    await clickHead(first.host);
    first.feed.dispose();
    // Act
    const reloaded = mount(d.h);
    await settle();
    // Assert
    expect(mergeRowIn(reloaded.host).getAttribute("data-expanded")).toBe("false");
    reloaded.feed.dispose();
  });

  it("keeps a merge bubble the reader opened open when the window blurs", async () => {
    // Arrange
    const d = recordingDaemon();
    const { feed, host } = mount(d.h);
    await settle();
    await clickHead(host);
    // Act
    window.dispatchEvent(new FocusEvent("blur"));
    await settle();
    // Assert
    expect(mergeRowIn(host).getAttribute("data-expanded")).toBe("true");
    feed.dispose();
  });

  it("keeps a merge bubble the reader opened open when the page goes hidden", async () => {
    // Arrange
    const d = recordingDaemon();
    const { feed, host } = mount(d.h);
    await settle();
    await clickHead(host);
    const visibility = vi.spyOn(document, "visibilityState", "get").mockReturnValue("hidden");
    // Act
    document.dispatchEvent(new Event("visibilitychange"));
    await settle();
    // Assert
    visibility.mockRestore();
    expect(mergeRowIn(host).getAttribute("data-expanded")).toBe("true");
    feed.dispose();
  });
});

/**
 * AN ASYNC MERGE BUBBLE STARTS COLLAPSED; ONLY A SYNC ONE OPENS ON ITS OWN
 * (owner ruling, 2026-10-14). The daemon ships an async merge's head folded at
 * every state; the feed draws it folded on first draw, through every push and
 * after a reload, and a reader's own open outlives every later push.
 */
describe("mountFeed: a page the host stops showing", () => {
  /** Mount on a presence the test switches, starting shown. */
  function mountShown() {
    const h = harness();
    const { scroll, host } = scrollHost();
    const presence = createPresence(document, true);
    presence.setShown(true);
    const feed = mountFeed(host, h.ctx, { renderers: stubRenderers(), scrollBox: scroll, presence });
    const hide = (): void => presence.setShown(false);
    return { feed, h, hide };
  }

  it("asks for the newest daemon page to free the rows older than it", async () => {
    // Arrange
    const { h, hide } = mountShown();
    await settle();

    // Act
    hide();
    await settle();

    // Assert
    expect(h.calls.getFeedPage.map((ask) => ask.page.case)).toEqual(["first"]);
  });

  it("stops trimming once disposed", async () => {
    // Arrange
    const { feed, h, hide } = mountShown();
    await settle();
    feed.dispose();

    // Act
    hide();
    await settle();

    // Assert
    expect(h.calls.getFeedPage).toHaveLength(0);
  });
});
