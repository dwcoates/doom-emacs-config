// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi, type MockInstance } from "vitest";
import { isStill } from "../bubble/still.js";
import { boxRect as scriptedRect } from "../dom-rect.js";
import { clone, create, type MessageInitShape } from "@bufbuild/protobuf";
import {
  OpenFeedResponseSchema,
  OpenFeedResumedSchema,
  type FeedResume,
  type OpenFeedResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_open_feed_pb";
import {
  FeedBreadcrumbSchema,
  FeedHoverStampSchema,
  FeedIdSchema,
  FeedPageSchema,
  FeedRowRemovedSchema,
  FeedRowRevisionSchema,
  FeedRowRolledBackSchema,
  FeedRowSchema,
  FeedSelectionSchema,
  FeedTurnEndedInterruptedInterjectionSchema,
  type FeedId,
  type FeedResponse,
  type FeedRow,
} from "../../../proto/gen/ts/frontend/v1/feed_pb";
import { GetFeedPageResponseSchema, type GetFeedPageResponse } from "../../../proto/gen/ts/agentrepl/v1/endpoint_get_feed_page_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import { hoverStampOf } from "../../src/feed/hover-stamp.js";
import { installPromptEcho } from "../../src/prompt-echo.js";
import { TurnIdSchema } from "../../../proto/gen/ts/conversation/v1/turn_pb";
import {
  forgetOwnTurns,
  rememberOwnTurn,
} from "../../src/composer/own-turns.js";
import {
  createFeedController,
  discardRow,
  isBubbleRow,
  type BubbleLike,
  type FeedController,
} from "../../src/feed/feed-view.js";
import {
  defaultBubbleBody,
  type RowContext,
} from "../../src/feed/renderers.js";
import {
  SELECTED_ENTRY_CLASS,
  SELECTED_ROW_ATTRIBUTE,
} from "../../src/feed/selected-entry.js";
import type { SelectionVisibility } from "../../src/feed/selection-visibility.js";
import { drawFeedSimpleToolCall } from "../../src/feed/cards/tool-call.js";
import { onDiscard, tickWhileShown } from "../../src/feed/ticking.js";
import {
  agentPromptRow,
  countingTicker,
  feedId,
  harness,
  toolCallRow,
  type CountingTicker,
  childRow,
  mergeRow,
  mergeTabRow,
  page,
  responseRow,
  selectionOf,
  separationRow,
  stubRenderers,
  subagentRow,
  turnEndedRow,
  userPromptRow,
  type Harness,
} from "./harness.js";
import { captureLogRecords, forwardedRecord, forwardedRecords } from "../log-capture.js";
import { fireIntersection } from "../intersection-observer.js";
import { FEED_LOAD_MORE_LABEL, WALK_LOADING_ATTRIBUTE, WALK_SPINNER_CLASS } from "../../src/feed/walk-control.js";
import {
  orderFor,
  withOrder,
  withPinnedOrder,
  withoutOrder,
} from "../feed-order.js";
import {
  TailFollow,
  createWalkHold,
  revealCenterDelta,
  type CenterTarget,
  type WalkHold,
} from "../../src/scroll.js";
import { responseCapLines } from "../../src/feed/cards/response.js";
import { EXPANDED_CLASS } from "../../src/expand.js";
import { selectable } from "../selectable.js";
import { sentTo } from "./addresses.js";
import { plainProse } from "../prose.js";
import { cascadedValue, inDocument } from "../stylesheet.js";

/** A scroll box's rect, for fixtures whose box is never measured for a collapse. */
const boxRect = (): DOMRect => ({ top: 0 }) as DOMRect;

beforeEach(() => {
  vi.useFakeTimers();
});
afterEach(() => {
  vi.useRealTimers();
});

/** A stub bubble: an element and a record of what was asked of it. */
function stubBubble(row: FeedRow): BubbleLike & { updates: number; expands: number } {
  const el = document.createElement("div");
  el.className = "stub-bubble";
  el.setAttribute("data-bubble", row.id?.value ?? "");
  return {
    element: el,
    updates: 0,
    expands: 0,
    update(): void {
      this.updates += 1;
    },
    async expand(): Promise<boolean> {
      this.expands += 1;
      return true;
    },
    isExpanded: () => false,
    isHeldOpenByReader: () => false,
    collapse: () => undefined,
    child: () => null,
    dispose: () => el.remove(),
  };
}

interface Fixture {
  h: Harness;
  host: HTMLElement;
  controller: FeedController;
  bubbles: Map<string, ReturnType<typeof stubBubble>>;
}

function fixture(
  h: Harness = harness(),
  overrides: Partial<RowContext> = {},
  opts: {
    feed?: FeedId;
    renderers?: Partial<Parameters<typeof stubRenderers>[0]>;
    /** Told the context each bubble row is built with. */
    onBubble?: (row: FeedRow, rc: RowContext) => void;
    /** The page's scroll box, tail owner and walk hold; none by default. */
    scroll?: Parameters<typeof createFeedController>[0]["scroll"];
  } = {},
): Fixture {
  const host = document.createElement("div");
  document.body.replaceChildren(host);
  const bubbles = new Map<string, ReturnType<typeof stubBubble>>();
  const controller = createFeedController({
    ctx: h.ctx,
    host,
    feed: opts.feed ?? "root",
    renderers: stubRenderers(opts.renderers),
    body: defaultBubbleBody,
    revealRow: async () => false,
    bubble: (row, rc) => {
      opts.onBubble?.(row, rc);
      const bubble = stubBubble(row);
      bubbles.set(row.id?.value ?? "", bubble);
      return bubble;
    },
    bodyContext: {
      ctx: h.ctx,
      arrival: "page",
      feed: "root",
      row: create(FeedRowSchema, {}),
      revealRow: async () => false,
      ...overrides,
    },
    scroll: opts.scroll,
  });
  return { h, host, controller, bubbles };
}

/** A walk hold for a fixture that does not test it: its frames never run. */
function inertHold(): WalkHold {
  return createWalkHold(document.createElement("div"), () => undefined);
}

/** The row ids the host currently draws, in order. */
function drawnIds(host: HTMLElement): string[] {
  return [...host.querySelectorAll(".feed-rows > [data-feed-row]")].map(
    (el) => el.getAttribute("data-feed-row") ?? "",
  );
}

async function settle(): Promise<void> {
  for (let i = 0; i < 30; i += 1) await vi.advanceTimersByTimeAsync(0);
}

describe("isBubbleRow", () => {
  it("recognizes a sync subagent", () => {
    expect(isBubbleRow(subagentRow("b"))).toBe(true);
  });

  it("recognizes a detached subagent", () => {
    expect(isBubbleRow(subagentRow("b", { detached: true }))).toBe(true);
  });

  it("recognizes a merge", () => {
    expect(isBubbleRow(mergeRow("m"))).toBe(true);
  });

  it("recognizes a child's bubble", () => {
    expect(isBubbleRow(childRow("c"))).toBe(true);
  });

  it("does not mistake an ordinary activity for a bubble", () => {
    expect(isBubbleRow(responseRow("r"))).toBe(false);
  });

  it("recognizes a detached shell head", () => {
    const row = create(FeedRowSchema, {
      id: feedId("s"),
      order: orderFor("s"),
      row: { case: "shellHead", value: { command: { text: "npm run dev" } } },
    });
    expect(isBubbleRow(row)).toBe(true);
  });

  it("does not mistake a shell's spool body for a bubble", () => {
    // The spool BODY (detached_shell) rides the sub-feed as an ordinary row; only
    // the HEAD (shell_head) is the expandable bubble.
    const row = create(FeedRowSchema, {
      id: feedId("s"),
      order: orderFor("s"),
      row: { case: "detachedShell", value: { shell: {} } },
    });
    expect(isBubbleRow(row)).toBe(false);
  });
});

describe("createFeedController: every bubble carries the question control", () => {
  function peerMessageRow(id: string) {
    return create(FeedRowSchema, {
      id: feedId(id),
      order: orderFor(id),
      row: {
        case: "peerMessage",
        value: {
          from: { name: { text: "sender" }, sender: { case: "workspace", value: {} } },
          prose: plainProse("hello"),
        },
      },
    });
  }

  it.each([
    ["a user prompt", () => userPromptRow("q1", "1")],
    ["an agent prompt", () => agentPromptRow("q1", "vetter", "go")],
    ["a peer message", () => peerMessageRow("q1")],
  ])("draws it on %s asking about its own row", (_name, row) => {
    // Arrange
    const { controller, host } = fixture();
    // Act
    controller.applyPage(page([row()]), "replace");
    // Assert
    expect(host.querySelector(".question-control")?.getAttribute("data-asks-about")).toBe("q1");
  });
});

describe("createFeedController: painting a page", () => {
  it("names the feed it draws", () => {
    const { host } = fixture();
    expect(host.getAttribute("data-feed")).toBe("root");
  });

  it("paints a page oldest → newest, in the served order", () => {
    const { controller, host } = fixture();
    controller.applyPage(
      page([userPromptRow("a", "1"), responseRow("b")]),
      "replace",
    );
    expect(drawnIds(host)).toEqual(["a", "b"]);
  });

  it("stamps each row with its own kind", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("a", "1")]), "replace");
    expect(
      host.querySelector("[data-feed-row]")?.getAttribute("data-row-kind"),
    ).toBe("userPrompt");
  });

  it("stamps an activity row with its unit as well", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("b")]), "replace");
    expect(
      host.querySelector('[data-feed-row="b"]')?.getAttribute("data-unit"),
    ).toBe("response");
  });

  it("stamps the turn a row belongs to, so a composer can find its prompt", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("a", "1", "turn-7")]), "replace");
    expect(
      host.querySelector('[data-feed-row="a"]')?.getAttribute("data-turn"),
    ).toBe("turn-7");
  });

  it("tells the prompt echo timing it drew a user prompt, naming the row's turn", () => {
    const drawn: string[] = [];
    const uninstall = installPromptEcho({ echoed: () => undefined, drawn: (turn) => drawn.push(turn) });
    const { controller } = fixture();
    controller.applyPage(page([userPromptRow("a", "1", "turn-7"), responseRow("r1")]), "replace");
    uninstall();
    expect(drawn).toEqual(["turn-7"]);
  });

  it("marks a row whose turn this page submitted", () => {
    const { controller, host } = fixture();
    rememberOwnTurn(create(TurnIdSchema, { value: "turn-7" }));
    controller.applyPage(page([userPromptRow("a", "1", "turn-7")]), "replace");
    expect(
      host.querySelector('[data-feed-row="a"]')?.getAttribute("data-mine"),
    ).toBe("true");
    forgetOwnTurns();
  });

  it("makes no claim on a row from another submitter's turn", () => {
    const { controller, host } = fixture();
    rememberOwnTurn(create(TurnIdSchema, { value: "turn-mine" }));
    controller.applyPage(page([userPromptRow("a", "1", "turn-7")]), "replace");
    expect(
      host.querySelector('[data-feed-row="a"]')?.hasAttribute("data-mine"),
    ).toBe(false);
    forgetOwnTurns();
  });

  it("drops the turn from a re-pushed row that no longer names one", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("a", "1", "turn-7")]), "replace");
    controller.upsert(userPromptRow("a", "1"));
    expect(
      host.querySelector('[data-feed-row="a"]')?.hasAttribute("data-turn"),
    ).toBe(false);
  });

  it("stamps no turn on a row that belongs to none", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("a", "1")]), "replace");
    expect(
      host.querySelector('[data-feed-row="a"]')?.hasAttribute("data-turn"),
    ).toBe(false);
  });

  it("dispatches an activity unit to its own renderer", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("b")]), "replace");
    expect(host.querySelector(".stub-response")).not.toBeNull();
  });

  it("re-opens a merge bubble the reader had open across a page replace", () => {
    // Arrange
    const { controller, bubbles } = fixture();
    controller.applyPage(page([mergeRow("m1")]), "replace");
    const before = bubbles.get("m1");
    before?.element.setAttribute("data-merge-bubble", "");
    if (before !== undefined) {
      before.isExpanded = () => true;
      before.isHeldOpenByReader = () => true;
    }
    // Act
    controller.applyPage(page([mergeRow("m1")]), "replace");
    // Assert
    expect(bubbles.get("m1")?.expands).toBe(1);
  });

  it("leaves a merge bubble open only by the daemon's fold to the replaced row's fold", () => {
    // Arrange
    const { controller, bubbles } = fixture();
    controller.applyPage(page([mergeRow("m1")]), "replace");
    const before = bubbles.get("m1");
    before?.element.setAttribute("data-merge-bubble", "");
    if (before !== undefined) before.isExpanded = () => true;
    // Act
    controller.applyPage(page([mergeRow("m1")]), "replace");
    // Assert
    expect(bubbles.get("m1")?.expands).toBe(0);
  });

  it("leaves a subagent bubble the reader had open to the replace", () => {
    // Arrange
    const { controller, bubbles } = fixture();
    controller.applyPage(page([subagentRow("b1")]), "replace");
    const before = bubbles.get("b1");
    if (before !== undefined) {
      before.isExpanded = () => true;
      before.isHeldOpenByReader = () => true;
    }
    // Act
    controller.applyPage(page([subagentRow("b1")]), "replace");
    // Assert
    expect(bubbles.get("b1")?.expands).toBe(0);
  });

  it("replaces the rows whole on a newest page, accumulating nothing", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    controller.applyPage(page([responseRow("b")]), "replace");
    expect(drawnIds(host)).toEqual(["b"]);
  });

  it("refuses a page whose result arm is unset", () => {
    const { controller } = fixture();
    expect(() =>
      controller.applyPage(create(FeedPageSchema, {}), "replace"),
    ).toThrow(MalformedView);
  });
});

describe("createFeedController: resuming", () => {
  /** ROW at REVISION. */
  function revised(row: FeedRow, revision: string): FeedRow {
    const copy = clone(FeedRowSchema, row);
    copy.revision = create(FeedRowRevisionSchema, { digest: revision });
    return copy;
  }

  it("names nothing to resume from before a page is placed", () => {
    const { controller } = fixture();
    expect(controller.resume()).toBeUndefined();
  });

  it("names every row it drew at its revision, and none it drew without one", () => {
    const { controller } = fixture();
    controller.applyPage(page([revised(userPromptRow("a", "1"), "r1"), userPromptRow("b", "2")]), "replace");
    expect(controller.resume()?.held.map((row) => [row.id?.value, row.revision?.digest])).toEqual([["a", "r1"]]);
  });

  it("draws a resumed page's failure where the rows would be", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("a", "1")]), "replace");
    const failed = create(FeedPageSchema, {
      result: { case: "error", value: { headline: { text: "gap", tone: "red" }, kind: { case: "historyReplayTruncated", value: { reason: "cut" } } } },
    });
    controller.applyResumed(failed, create(OpenFeedResumedSchema, {}));
    expect(host.querySelector("[data-page-error]")).not.toBeNull();
  });

  it("replaces the rows with a first open's whole page", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("a", "1")]), "replace");
    controller.applyOpened(page([userPromptRow("b", "2")]), undefined);
    expect(drawnIds(host)).toEqual(["b"]);
  });

  it("places a resumed open's rows among the rows held", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("a", "1")]), "replace");
    controller.applyOpened(page([userPromptRow("b", "2")]), create(OpenFeedResumedSchema, { standing: [feedId("a"), feedId("b")] }));
    expect(drawnIds(host)).toEqual(["a", "b"]);
  });
});

// A REOPEN IS A STEP OF THE WALK QUEUE (FeedController.reopen). Regression,
// 2026-12-03: a "load previous page" clicked while a resume was in flight
// paged above the predecessor daemon's key, and its page re-pushed the held
// prompt row at the successor's key, logged as a broken order invariant
// 11ms before the resume rekeyed the same row as handled.
describe("createFeedController: reopening", () => {
  /** A resumed open's success: PAGE, with STANDING named still on it. */
  function resumedAnswer(rows: FeedRow[], standing: string[]): OpenFeedResponse {
    return create(OpenFeedResponseSchema, {
      result: {
        case: "success",
        value: { page: page(rows), resumed: create(OpenFeedResumedSchema, { standing: standing.map(feedId) }) },
      },
    });
  }

  /** A page holding a prompt at k0100 and a response at k0200, with older pages above. */
  function heldPage(): ReturnType<typeof page> {
    return page([withOrder(userPromptRow("p", "1"), "k0100"), withOrder(responseRow("r"), "k0200")], { hasMore: true });
  }

  /** An OPEN whose answer the test hands over, and the resume it was asked with. */
  function deferredOpen(): {
    open: (resume: FeedResume | undefined) => Promise<OpenFeedResponse | null>;
    asked: () => FeedResume | undefined | "unasked";
    answer: (response: OpenFeedResponse | null) => void;
  } {
    let asked: FeedResume | undefined | "unasked" = "unasked";
    let answer: (response: OpenFeedResponse | null) => void = () => {
      throw new Error("the open was never asked");
    };
    return {
      open: (resume) => {
        asked = resume;
        return new Promise((resolve) => {
          answer = resolve;
        });
      },
      asked: () => asked,
      answer: (response) => answer(response),
    };
  }

  it("hands OPEN what the feed holds and applies its success", async () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(heldPage(), "replace");
    // Act
    const answered = await controller.reopen(async (resume) => {
      expect(resume?.held.length).toBe(controller.resume()?.held.length);
      return resumedAnswer([withOrder(responseRow("n"), "k0300")], ["p", "r", "n"]);
    });
    // Assert
    expect({ drawn: drawnIds(host), answered: answered?.result.case }).toEqual({ drawn: ["p", "r", "n"], answered: "success" });
  });

  it("applies nothing when OPEN gives up before an answer", async () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(heldPage(), "replace");
    // Act
    const answered = await controller.reopen(async () => null);
    // Assert
    expect({ drawn: drawnIds(host), answered }).toEqual({ drawn: ["p", "r"], answered: null });
  });

  it("applies nothing for a refusal, and answers it to the asker", async () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(heldPage(), "replace");
    // Act
    const answered = await controller.reopen(async () =>
      create(OpenFeedResponseSchema, { result: { case: "error", value: {} } }),
    );
    // Assert
    expect({ drawn: drawnIds(host), answered: answered?.result.case }).toEqual({ drawn: ["p", "r"], answered: "error" });
  });

  it("holds a walk asked meanwhile until the reopen's answer is placed", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, { result: { case: "success", value: page([withOrder(responseRow("o"), "k0050")]) } }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(heldPage(), "replace");
    const open = deferredOpen();
    const reopened = controller.reopen(open.open);
    // Act
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    // Assert
    expect(h.calls.getFeedPage).toEqual([]);
    open.answer(null);
    await reopened;
  });

  it("walks above the key the reopen placed, not the predecessor's", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, { result: { case: "success", value: page([withOrder(responseRow("o"), "k0050")]) } }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(heldPage(), "replace");
    const open = deferredOpen();
    const reopened = controller.reopen(open.open);
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    // Act
    open.answer(resumedAnswer([withOrder(userPromptRow("p", "1"), "k0300")], ["p", "r"]));
    await reopened;
    await settle();
    // Assert
    const ask = h.calls.getFeedPage[0]?.page;
    expect(ask?.case === "olderThan" ? ask.value.oldestHeld?.key : undefined).toBe("k0200");
  });

  it("records no order violation when the walk's page carries the resumed row's new key", async () => {
    // Arrange
    const capture = captureLogRecords();
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, {
          result: {
            case: "success",
            value: page([withOrder(responseRow("o"), "k0050"), withOrder(userPromptRow("p", "1"), "k0300")]),
          },
        }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(heldPage(), "replace");
    const open = deferredOpen();
    const reopened = controller.reopen(open.open);
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    // Act
    open.answer(resumedAnswer([withOrder(userPromptRow("p", "1"), "k0300")], ["p", "r"]));
    await reopened;
    await settle();
    // Assert
    const records = await forwardedRecords(capture);
    expect(records.filter((record) => record.operation === "feed.row-order-changed")).toEqual([]);
  });

  it("names the rows a walk already in flight placed once that walk lands", async () => {
    // Arrange
    let landWalk: (response: GetFeedPageResponse) => void = () => undefined;
    const h = harness({
      getFeedPage: () =>
        new Promise((resolve) => {
          landWalk = resolve;
        }),
    });
    const older = withOrder(responseRow("o"), "k0050");
    older.revision = create(FeedRowRevisionSchema, { digest: "ro" });
    const { controller, host } = fixture(h);
    controller.applyPage(heldPage(), "replace");
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    const open = deferredOpen();
    const reopened = controller.reopen(open.open);
    // Act
    landWalk(create(GetFeedPageResponseSchema, {
      result: { case: "success", value: page([older]) },
    }));
    await settle();
    // Assert
    const asked = open.asked();
    expect(asked === "unasked" ? "unasked" : asked?.held.map((row) => row.id?.value)).toContain("o");
    open.answer(null);
    await reopened;
  });
});

describe("createFeedController: upserts", () => {
  it("APPENDS an id it has not seen", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    controller.upsert(responseRow("b"));
    expect(drawnIds(host)).toEqual(["a", "b"]);
  });

  it("REPLACES a known id in place, which is how a response grows", () => {
    const { controller, host } = fixture();
    controller.applyPage(
      page([responseRow("a", "one"), responseRow("b")]),
      "replace",
    );
    controller.upsert(responseRow("a", "two"));
    expect(drawnIds(host)).toEqual(["a", "b"]);
  });

  it("redraws the replaced row's body", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a", "one")]), "replace");
    const before = host.querySelector('[data-feed-row="a"]')?.firstElementChild;
    controller.upsert(responseRow("a", "two"));
    expect(
      host.querySelector('[data-feed-row="a"]')?.firstElementChild,
    ).not.toBe(before);
  });

  it("keeps the row element itself across a replacement", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a", "one")]), "replace");
    const element = host.querySelector('[data-feed-row="a"]');
    controller.upsert(responseRow("a", "two"));
    expect(host.querySelector('[data-feed-row="a"]')).toBe(element);
  });

  it("redraws nothing for a row re-pushed exactly as drawn", () => {
    // Arrange -- REMOVED TRIGGER: the daemon repaints its opening page on
    // every turn open, and each unchanged row used to be rebuilt.
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a", "one")]), "replace");
    const before = host.querySelector('[data-feed-row="a"]')?.firstElementChild;
    // Act
    controller.upsert(responseRow("a", "one"));
    // Assert
    expect(host.querySelector('[data-feed-row="a"]')?.firstElementChild).toBe(
      before,
    );
  });

  it("does not ask the tail owner to follow for an unchanged re-push", () => {
    // Arrange
    const h = harness();
    const host = document.createElement("div");
    document.body.replaceChildren(host);
    const follows: number[] = [];
    const tail = {
      follow: () => follows.push(1),
      initialPlacement: () => undefined,
    };
    const controller = createFeedController({
      ctx: h.ctx,
      host,
      feed: "root",
      renderers: stubRenderers(),
      body: defaultBubbleBody,
      revealRow: async () => false,
      bubble: (row) => stubBubble(row),
      bodyContext: {
        ctx: h.ctx,
        arrival: "page",
        feed: "root",
        row: create(FeedRowSchema, {}),
        revealRow: async () => false,
      },
      scroll: {
        box: {
          scrollTop: 0,
          scrollHeight: 0,
          clientHeight: 0,
          getBoundingClientRect: boxRect,
        },
        tail: tail as never,
        hold: inertHold(),
      },
    });
    controller.applyPage(page([responseRow("a", "one")]), "replace");
    follows.length = 0;
    // Act
    controller.upsert(responseRow("a", "one"));
    // Assert
    expect(follows).toEqual([]);
  });

  it("records an unchanged re-push at DEBUG", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { controller } = fixture();
    controller.applyPage(page([responseRow("a", "one")]), "replace");
    // Act
    controller.upsert(responseRow("a", "one"));
    // Assert
    const record = await forwardedRecord(capture, "feed.row-unchanged");
    expect(record.context).toMatchObject({ feed: "root", row: "a" });
  });

  it("leaves a body its renderer updated in place in the document", () => {
    // Arrange -- a renderer that hands back the element it drew before, as the
    // response bubble does so its scroll box keeps the reader's position.
    const inPlace = (_u: unknown, rc: RowContext): HTMLElement =>
      rc.previous ?? document.createElement("div");
    const { controller, host } = fixture(
      undefined,
      {},
      { renderers: { response: inPlace } },
    );
    controller.applyPage(page([responseRow("a", "one")]), "replace");
    const row = host.querySelector('[data-feed-row="a"]');
    if (row === null) throw new Error("row a is not drawn");
    const observer = new MutationObserver(() => undefined);
    observer.observe(row, { childList: true });
    // Act
    controller.upsert(responseRow("a", "two"));
    // Assert -- nothing was removed from the row, so nothing re-attached.
    expect(
      observer.takeRecords().flatMap((record) => [...record.removedNodes]),
    ).toEqual([]);
  });

  it("keeps a box the reader scrolled when its card is re-pushed", () => {
    // Arrange -- a card whose output box the reader scrolled 80px into.
    const boxed = (): HTMLElement => {
      const card = document.createElement("div");
      const box = document.createElement("pre");
      box.className = "tool-output";
      card.append(box);
      return card;
    };
    const { controller, host } = fixture(
      undefined,
      {},
      { renderers: { response: boxed } },
    );
    controller.applyPage(page([responseRow("a", "one")]), "replace");
    const box = host.querySelector<HTMLElement>(
      '[data-feed-row="a"] .tool-output',
    );
    if (box === null) throw new Error("the card drew no box");
    box.scrollTop = 80;
    // Act
    controller.upsert(responseRow("a", "two"));
    // Assert -- the same box, still where the reader left it.
    expect([
      host.querySelector('[data-feed-row="a"] .tool-output') === box,
      box.scrollTop,
    ]).toEqual([true, 80]);
  });

  it("refuses a row with no id, the id being the upsert key", () => {
    const { controller } = fixture();
    expect(() => controller.upsert(create(FeedRowSchema, {}))).toThrow(
      MalformedView,
    );
  });
});

// THE FEED BEGINS AT THE NEWEST SEPARATION. A compaction or a clear arriving on
// the tail says the rows above it are no longer the conversation; the daemon
// stops serving them, and the client stops showing them.

describe("createFeedController: the newest separation bounds the feed", () => {
  it("drops every row above a compaction that arrives", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a"), responseRow("b")]), "replace");
    controller.upsert(separationRow("cut"));
    expect(drawnIds(host)).toEqual(["cut"]);
  });

  it("drops every row above a clear that arrives", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    controller.upsert(separationRow("cut", "cleared"));
    expect(drawnIds(host)).toEqual(["cut"]);
  });

  it("keeps the rows that arrive after the separation", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    controller.upsert(separationRow("cut"));
    controller.upsert(responseRow("b"));
    expect(drawnIds(host)).toEqual(["cut", "b"]);
  });

  it("collapses consecutive compactions onto the newest divider", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    controller.upsert(separationRow("cut-1"));
    controller.upsert(responseRow("b"));
    controller.upsert(separationRow("cut-2"));
    expect(drawnIds(host)).toEqual(["cut-2"]);
  });

  it("keeps the rows above a compaction that FAILED, which cut nothing", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    controller.upsert(separationRow("cut", "compactionFailed"));
    expect(drawnIds(host)).toEqual(["a", "cut"]);
  });

  it("stops offering older pages when a clear arrives", () => {
    // Arrange: a feed whose page had more above it.
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    // Act
    controller.upsert(separationRow("cut", "cleared"));
    // Assert
    expect(controller.hasMoreHistory()).toBe(false);
    expect(host.querySelector("[data-load-more]")).toBeNull();
  });

  it("stops offering older pages when a clear arrives with nothing held above it", () => {
    // Arrange: an empty page that had more above it.
    const { controller, host } = fixture();
    controller.applyPage(page([], { hasMore: true }), "replace");
    // Act
    controller.upsert(separationRow("cut", "cleared"));
    // Assert
    expect(controller.hasMoreHistory()).toBe(false);
    expect(host.querySelector("[data-load-more]")).toBeNull();
  });

  it("records the walk ending at a clear at INFO", async () => {
    const capture = captureLogRecords();
    const { controller } = fixture();
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    controller.upsert(separationRow("cut", "cleared"));
    const record = await forwardedRecord(capture, "feed.walk-ended-at-clear");
    expect(record.level.case).toBe("info");
    expect(record.context).toMatchObject({ row: "cut" });
  });

  it("keeps the rows paged back above a divider it holds when the divider is pushed again", () => {
    // Arrange: an older row's key sorts above the cut, and the walk loaded it.
    const older = responseRow("older");
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    controller.upsert(separationRow("cut"));
    controller.applyPage(page([older]), "prepend");
    // Act: the daemon pushes the held divider again.
    controller.upsert(separationRow("cut"));
    // Assert
    expect(drawnIds(host)).toEqual(["older", "cut"]);
  });

  it("truncates when a held row is pushed again as a divider that bounds the feed", () => {
    // Arrange: a held marker that cut nothing.
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a"), separationRow("cut", "compactionFailed")]), "replace");
    // Act
    controller.upsert(separationRow("cut", "cleared"));
    // Assert
    expect(drawnIds(host)).toEqual(["cut"]);
  });

  it("records the drop at INFO with the count it dropped", async () => {
    const capture = captureLogRecords();
    const { controller } = fixture();
    controller.applyPage(page([responseRow("a"), responseRow("b")]), "replace");
    controller.upsert(separationRow("cut"));
    const record = await forwardedRecord(
      capture,
      "feed.truncated-at-separation",
    );
    expect(record.level.case).toBe("info");
    expect(record.context).toMatchObject({ dropped: 2 });
  });
});

// A REMOVAL is the DUAL of an upsert, delivered live on the same tail: the
// daemon retired a row (a foreground Bash that detached, its running tool card
// retired in favor of the shell bubble), so an already-open feed must drop it
// live rather than show it stale until a reload.

/** A removal row: only its id, and the arm that says "drop the row it keys". */
function removedRow(id: string): FeedRow {
  return create(FeedRowSchema, {
    id: feedId(id),
    order: orderFor(id),
    row: { case: "removed", value: create(FeedRowRemovedSchema, {}) },
  });
}

/** A removal the daemon made because the row's turn is being rolled back. */
/** The daemon's newest page, holding ROWS, with older rows above it. */
function newestPageAnswer(rows: readonly FeedRow[]) {
  return create(GetFeedPageResponseSchema, { result: { case: "success", value: page(rows, { hasMore: true }) } });
}

function rolledBackRow(id: string): FeedRow {
  return create(FeedRowSchema, {
    id: feedId(id),
    order: orderFor(id),
    row: { case: "removed", value: create(FeedRowRemovedSchema, { rolledBack: create(FeedRowRolledBackSchema, {}) }) },
  });
}

describe("createFeedController: a live removal drops the row", () => {
  it("drops the removed row's element from the feed", () => {
    // Arrange.
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a"), responseRow("b")]), "replace");
    // Act.
    controller.upsert(removedRow("a"));
    // Assert.
    expect(drawnIds(host)).toEqual(["b"]);
  });

  it("disposes the removed row's bubble", () => {
    // Arrange: a bubble row, its dispose counted.
    const { controller, bubbles } = fixture();
    controller.applyPage(page([subagentRow("b1")]), "replace");
    let disposals = 0;
    const bubble = bubbles.get("b1")!;
    const inner = bubble.dispose.bind(bubble);
    bubble.dispose = () => {
      disposals += 1;
      inner();
    };
    // Act.
    controller.upsert(removedRow("b1"));
    // Assert.
    expect(disposals).toBe(1);
  });

  it("stops the removed row's clocks", () => {
    // Arrange: a running tool-call card holding a live clock.
    const ticker = countingTicker();
    const { controller } = fixture(
      harness({ ticker }),
      {},
      {
        renderers: { simpleToolCall: drawFeedSimpleToolCall },
      },
    );
    controller.applyPage(page([toolCallRow("t", "running")]), "replace");
    expect(ticker.live()).toBe(1);
    // Act.
    controller.upsert(removedRow("t"));
    // Assert.
    expect(ticker.live()).toBe(0);
  });

  it("is a no-op for a row it does not hold", () => {
    // Arrange.
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    // Act.
    controller.upsert(removedRow("ghost"));
    // Assert.
    expect(drawnIds(host)).toEqual(["a"]);
  });
});

// A FEED EMPTIED WHOLE. A workspace bound to a different vendor conversation
// has its feed RESET daemon-side: every row is retired at once, each as an
// ordinary removal on the same tail. The reader must end up looking at an
// empty feed and then at the newly bound conversation alone — never at the
// last rows of the conversation it no longer runs.

describe("createFeedController: a feed emptied whole", () => {
  it("draws nothing once every row has been removed", () => {
    // Arrange.
    const { controller, host } = fixture();
    controller.applyPage(
      page([responseRow("a"), responseRow("b"), responseRow("c")]),
      "replace",
    );
    // Act.
    for (const id of ["a", "b", "c"]) controller.upsert(removedRow(id));
    // Assert.
    expect(drawnIds(host)).toEqual([]);
  });

  it("draws the newly bound conversation alone after the emptying", () => {
    // Arrange.
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a"), responseRow("b")]), "replace");
    for (const id of ["a", "b"]) controller.upsert(removedRow(id));
    // Act.
    controller.upsert(responseRow("new-1"));
    // Assert.
    expect(drawnIds(host)).toEqual(["new-1"]);
  });

  it("disposes every emptied row's bubble", () => {
    // Arrange: two bubble rows, their disposals counted.
    const { controller, bubbles } = fixture();
    controller.applyPage(
      page([subagentRow("b1"), subagentRow("b2")]),
      "replace",
    );
    let disposals = 0;
    for (const id of ["b1", "b2"]) {
      const bubble = bubbles.get(id)!;
      const inner = bubble.dispose.bind(bubble);
      bubble.dispose = () => {
        disposals += 1;
        inner();
      };
    }
    // Act.
    for (const id of ["b1", "b2"]) controller.upsert(removedRow(id));
    // Assert.
    expect(disposals).toBe(2);
  });

  it("stops every emptied row's clocks", () => {
    // Arrange: two running tool-call cards, each holding a live clock.
    const ticker = countingTicker();
    const { controller } = fixture(
      harness({ ticker }),
      {},
      {
        renderers: { simpleToolCall: drawFeedSimpleToolCall },
      },
    );
    controller.applyPage(
      page([toolCallRow("t1", "running"), toolCallRow("t2", "running")]),
      "replace",
    );
    expect(ticker.live()).toBe(2);
    // Act.
    for (const id of ["t1", "t2"]) controller.upsert(removedRow(id));
    // Assert.
    expect(ticker.live()).toBe(0);
  });

  it("draws a row id the emptying dropped as a fresh row rather than twice", () => {
    // Arrange: the new conversation happens to reuse an id of the old one.
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    controller.upsert(removedRow("a"));
    // Act.
    controller.upsert(responseRow("a"));
    // Assert.
    expect(drawnIds(host)).toEqual(["a"]);
  });

  it("empties on a page that serves no rows at all", () => {
    // Arrange: the reader re-opens the feed after the bind instead of
    // streaming the removals, and the daemon serves it an empty newest page.
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a"), responseRow("b")]), "replace");
    // Act.
    controller.applyPage(page([]), "replace");
    // Assert.
    expect(drawnIds(host)).toEqual([]);
  });
});

describe("discardRow", () => {
  /** A drawn row's state: its element in the document, and a bubble spy or none. */
  function drawnRow(withBubble: boolean) {
    const element = document.createElement("article");
    document.body.replaceChildren(element);
    let disposed = 0;
    const bubble = withBubble ? ({ dispose: () => { disposed += 1; } } as unknown as BubbleLike) : null;
    return { state: { element, bubble }, disposed: () => disposed };
  }

  it("disposes the row's bubble", () => {
    // Arrange
    const r = drawnRow(true);
    // Act
    discardRow(r.state);
    // Assert
    expect(r.disposed()).toBe(1);
  });

  it("runs the element's discard hooks, so its clocks and measurers stop", () => {
    // Arrange
    const r = drawnRow(false);
    let stopped = 0;
    onDiscard(r.state.element, () => { stopped += 1; });
    // Act
    discardRow(r.state);
    // Assert
    expect(stopped).toBe(1);
  });

  it("takes the element out of the document", () => {
    // Arrange
    const r = drawnRow(false);
    // Act
    discardRow(r.state);
    // Assert
    expect(r.state.element.isConnected).toBe(false);
  });

  it("drops a row with no bubble without failing", () => {
    // Arrange
    const r = drawnRow(false);
    // Act + Assert
    expect(() => discardRow(r.state)).not.toThrow();
  });
});

describe("createFeedController: nesting", () => {
  it("nests a row inside the container it names", () => {
    const { controller, host } = fixture();
    controller.applyPage(
      page([responseRow("a"), responseRow("b", "x", "a")]),
      "replace",
    );
    expect(
      host.querySelector('[data-feed-row="a"] [data-nest] [data-feed-row="b"]'),
    ).not.toBeNull();
  });

  it("draws a row whose container is unknown at the top level rather than dropping it", () => {
    const { controller, host } = fixture();
    controller.applyPage(
      page([responseRow("b", "x", "never-seen")]),
      "replace",
    );
    expect(drawnIds(host)).toEqual(["b"]);
  });
});

describe("createFeedController: the walk", () => {
  it("shows the load-more control while older rows exist", () => {
    const { controller, host } = fixture();
    controller.applyPage(
      page([responseRow("a")], { hasMore: true }),
      "replace",
    );
    expect(host.querySelector<HTMLElement>("[data-load-more]")?.hidden).toBe(
      false,
    );
  });

  it("draws the load-more control as its spinner alone, with no text", () => {
    // Arrange
    const { controller, host } = fixture();

    // Act
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");

    // Assert
    const control = host.querySelector("[data-load-more]");
    if (control === null) throw new Error("the feed drew no load-more control");
    expect({
      text: control.textContent,
      spinners: control.querySelectorAll(`.${WALK_SPINNER_CLASS}`).length,
      children: control.children.length,
      label: control.getAttribute("aria-label"),
    }).toEqual({ text: "", spinners: 1, children: 1, label: FEED_LOAD_MORE_LABEL });
  });

  it("takes it away once the walk reaches the start", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    // A feed at its start offers no way further back, and an inert control the
    // reader can see is a promise the feed cannot keep: it is detached, not
    // merely hidden.
    expect(host.querySelector("[data-load-more]")).toBeNull();
  });

  it("asks for the NEXT page, continuing the daemon's own walk", async () => {
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, {
          result: {
            case: "success",
            value: page([withOrder(responseRow("older"), "a")]),
          },
        }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(
      page([responseRow("a")], { hasMore: true }),
      "replace",
    );
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    expect(h.calls.getFeedPage[0]?.page.case).toBe("olderThan");
  });

  it("names the oldest row it holds as the row to page above", async () => {
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, {
          result: { case: "success", value: page([withOrder(responseRow("older"), "a")]) },
        }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    const ask = h.calls.getFeedPage[0]?.page;
    expect(ask?.case === "olderThan" ? ask.value.oldestHeld?.key : undefined).toBe(responseRow("a").order?.key);
  });

  it("asks for the newest page when it holds no row", async () => {
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, { result: { case: "success", value: page([responseRow("a")]) } }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([], { hasMore: true }), "replace");
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    expect(h.calls.getFeedPage[0]?.page.case).toBe("first");
  });

  it("prepends the older page above what is already drawn", async () => {
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, {
          result: {
            case: "success",
            value: page([withOrder(responseRow("older"), "a")]),
          },
        }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(
      page([responseRow("a")], { hasMore: true }),
      "replace",
    );
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    expect(drawnIds(host)).toEqual(["older", "a"]);
  });

  it("draws the daemon's refusal at the control that asked", async () => {
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, {
          result: { case: "error", value: {} },
        }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(
      page([responseRow("a")], { hasMore: true }),
      "replace",
    );
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    expect(host.querySelector(".refusal")?.getAttribute("data-arm")).toBe(
      "error",
    );
  });

  it("says so when the walk never reached the daemon", async () => {
    const h = harness({
      getFeedPage: () => {
        throw new Error("gone");
      },
    });
    const { controller, host } = fixture(h);
    controller.applyPage(
      page([responseRow("a")], { hasMore: true }),
      "replace",
    );
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    expect(host.querySelector(".refusal")?.getAttribute("data-arm")).toBe(
      "transport",
    );
  });
});

// A COMPACTION ON AN OPEN FEED STARTS A NEW WALK AT ITS DIVIDER. The rows above
// it leave the screen, and "load previous page" pages back into them from the
// divider (owner ruling, 2026-10-10).
describe("createFeedController: a live compaction re-reads the edge at its divider", () => {
  /** A newest page answered with the given edge. */
  function firstPageAnswer(rows: readonly FeedRow[], hasMore: boolean) {
    return create(GetFeedPageResponseSchema, { result: { case: "success", value: page(rows, { hasMore }) } });
  }

  it("asks for a fresh newest page once the divider is placed", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => firstPageAnswer([separationRow("cut")], true) });
    const { controller } = fixture(h);
    controller.applyPage(page([responseRow("a")]), "replace");
    // Act
    controller.upsert(separationRow("cut"));
    await settle();
    // Assert
    expect(h.calls.getFeedPage.map((ask) => ask.page.case)).toEqual(["first"]);
  });

  it("offers older pages from the divider even when the feed was at its start", async () => {
    // Arrange: a feed at its start.
    const h = harness({ getFeedPage: () => firstPageAnswer([separationRow("cut")], true) });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")]), "replace");
    // Act
    controller.upsert(separationRow("cut"));
    await settle();
    // Assert
    expect(controller.hasMoreHistory()).toBe(true);
    expect(host.querySelector("[data-load-more]")).not.toBeNull();
  });

  it("continues the NEW walk when the reader then asks for an older page", async () => {
    // Arrange: a feed whose old walk had more, re-anchored by a compaction.
    const h = harness({
      getFeedPage: (ask) =>
        ask.page.case === "first"
          ? firstPageAnswer([separationRow("cut")], true)
          : create(GetFeedPageResponseSchema, { result: { case: "success", value: page([]) } }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    controller.upsert(separationRow("cut"));
    await settle();
    // Act
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    // Assert
    const ask = h.calls.getFeedPage[1]?.page;
    expect(ask?.case === "olderThan" ? ask.value.oldestHeld?.key : undefined).toBe(separationRow("cut").order?.key);
  });

  it("leaves the rows on screen as they are", async () => {
    // Arrange: the fresh page carries a row the screen does not hold.
    const h = harness({
      getFeedPage: () => firstPageAnswer([separationRow("cut"), responseRow("unheld")], true),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")]), "replace");
    // Act
    controller.upsert(separationRow("cut"));
    await settle();
    // Assert
    expect(drawnIds(host)).toEqual(["cut"]);
  });

  it("takes the control away when nothing lies above the divider", async () => {
    // Arrange: an old walk with more, and a daemon with nothing above the cut.
    const h = harness({ getFeedPage: () => firstPageAnswer([separationRow("cut")], false) });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    // Act
    controller.upsert(separationRow("cut"));
    await settle();
    // Assert
    expect(controller.hasMoreHistory()).toBe(false);
    expect(host.querySelector("[data-load-more]")).toBeNull();
  });

  it("runs after an older page already asked for, never beside it", async () => {
    // Arrange: the reader asks for an older page on the old walk.
    const h = harness({
      getFeedPage: (ask) =>
        ask.page.case === "first"
          ? firstPageAnswer([separationRow("cut")], true)
          : create(GetFeedPageResponseSchema, {
              result: { case: "success", value: page([], { hasMore: true }) },
            }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    // Act: the compaction lands while that ask is still in the queue.
    controller.upsert(separationRow("cut"));
    await settle();
    // Assert: the older page asked first landed first, and the divider is
    // what the next older page is asked above.
    expect(h.calls.getFeedPage.map((ask) => ask.page.case)).toEqual(["olderThan", "first"]);
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    const ask = h.calls.getFeedPage[2]?.page;
    expect(ask?.case === "olderThan" ? ask.value.oldestHeld?.key : undefined).toBe(separationRow("cut").order?.key);
  });

  it("does not re-anchor at a clear", async () => {
    // Arrange
    const h = harness();
    const { controller } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    // Act
    controller.upsert(separationRow("cut", "cleared"));
    await settle();
    // Assert
    expect(h.calls.getFeedPage).toEqual([]);
  });

  it("does not re-anchor at a compaction that failed", async () => {
    // Arrange
    const h = harness();
    const { controller } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    // Act
    controller.upsert(separationRow("cut", "compactionFailed"));
    await settle();
    // Assert
    expect(h.calls.getFeedPage).toEqual([]);
  });

  it("says so at the control when the daemon could not be reached", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () => {
        throw new Error("gone");
      },
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    // Act
    controller.upsert(separationRow("cut"));
    await settle();
    // Assert: the refusal stands and the control is usable again.
    expect(host.querySelector(".refusal")?.getAttribute("data-arm")).toBe("transport");
    expect(host.querySelector<HTMLButtonElement>("[data-load-more]")?.disabled).toBe(false);
  });

  it("draws the daemon's refusal at the control, as an older page's ask does", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () => create(GetFeedPageResponseSchema, { result: { case: "error", value: {} } }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    // Act
    controller.upsert(separationRow("cut"));
    await settle();
    // Assert
    expect(host.querySelector(".refusal")?.getAttribute("data-arm")).toBe("error");
  });

  it("records the re-anchor at INFO with its divider", async () => {
    // Arrange
    const capture = captureLogRecords();
    const h = harness({ getFeedPage: () => firstPageAnswer([separationRow("cut")], true) });
    const { controller } = fixture(h);
    controller.applyPage(page([responseRow("a")]), "replace");
    // Act
    controller.upsert(separationRow("cut"));
    await settle();
    // Assert
    const record = await forwardedRecord(capture, "feed.walk-reanchored");
    expect(record.level.case).toBe("info");
    expect(record.context).toMatchObject({ row: "cut", edge: "hasMore" });
  });
});

describe("createFeedController: the page error", () => {
  /** A page that could not be completed. */
  function errorPage() {
    return create(FeedPageSchema, {
      result: {
        case: "error",
        value: {
          headline: { text: "history has a gap", tone: "red" },
          kind: {
            case: "historyReplayTruncated",
            value: {
              fromSeq: 1n,
              stopAtSeq: 9n,
              delivered: 2n,
              reason: "store closed",
            },
          },
        },
      },
    });
  }

  it("draws the daemon's own sentence where the rows would be", () => {
    const { controller, host } = fixture();
    controller.applyPage(errorPage(), "replace");
    expect(host.querySelector(".feed-page-error-headline")?.textContent).toBe(
      "history has a gap",
    );
  });

  it("names the typed evidence's arm", () => {
    const { controller, host } = fixture();
    controller.applyPage(errorPage(), "replace");
    expect(
      host.querySelector("[data-page-error]")?.getAttribute("data-page-error"),
    ).toBe("historyReplayTruncated");
  });

  it("draws the evidence's own reason", () => {
    const { controller, host } = fixture();
    controller.applyPage(errorPage(), "replace");
    expect(host.querySelector(".feed-page-error-evidence")?.textContent).toBe(
      "store closed",
    );
  });

  it("paints the headline in the tone the daemon chose", () => {
    const { controller, host } = fixture();
    controller.applyPage(errorPage(), "replace");
    expect(host.querySelector(".feed-page-error")?.className).toContain(
      "tone-red",
    );
  });

  it("refuses a tone outside the shared vocabulary", () => {
    const { controller } = fixture();
    const bad = create(FeedPageSchema, {
      result: {
        case: "error",
        value: {
          headline: { text: "x", tone: "teal" },
          kind: { case: "historyReplayTruncated", value: { reason: "r" } },
        },
      },
    });
    expect(() => controller.applyPage(bad, "replace")).toThrow(MalformedView);
  });
});

describe("createFeedController: a malformed row", () => {
  /** A response row whose unit arm is unset. */
  function unreadableRow(): FeedRow {
    return create(FeedRowSchema, {
      id: feedId("bad"),
      order: orderFor("bad"),
      row: { case: "activity", value: {} },
    });
  }

  it("draws the compact placeholder rather than blanking the feed", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([unreadableRow(), responseRow("ok")]), "replace");
    expect(host.querySelector(".row-malformed")).not.toBeNull();
  });

  it("keeps drawing every other row", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([unreadableRow(), responseRow("ok")]), "replace");
    expect(host.querySelector(".stub-response")).not.toBeNull();
  });

  it("names the path the refusal happened at", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([unreadableRow()]), "replace");
    expect(host.querySelector(".row-malformed")?.textContent).toContain(
      "FeedTurnActivity.unit",
    );
  });

  it("reports the failure once, as frame_undecodable", () => {
    const { controller, h } = fixture();
    controller.applyPage(page([unreadableRow()]), "replace");
    expect(h.sink.reported).toEqual(["frameUndecodable"]);
  });

  it("draws a merge tab that arrived on a feed that is not a merge bubble", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([mergeTabRow("t")]), "replace");
    // INSIDE a merge bubble the strip consumes the tab and this path is never
    // reached; anywhere else the tab is still a row the daemon served, and
    // dropping it would hide a phase of a real run (src/feed/merge/tab-row.ts).
    expect(drawnIds(host)).toEqual(["t"]);
  });
});

describe("createFeedController: bubbles", () => {
  it("hands a bubble row to the bubble factory rather than a card renderer", () => {
    const { controller, bubbles } = fixture();
    controller.applyPage(page([subagentRow("b1")]), "replace");
    expect(bubbles.has("b1")).toBe(true);
  });

  it("puts the bubble's own element in the row", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([subagentRow("b1")]), "replace");
    expect(
      host.querySelector('[data-feed-row="b1"] .stub-bubble'),
    ).not.toBeNull();
  });

  it("UPDATES the bubble on a re-push rather than rebuilding it", () => {
    const { controller, bubbles } = fixture();
    controller.applyPage(page([subagentRow("b1")]), "replace");
    const element = bubbles.get("b1")?.element;
    controller.upsert(subagentRow("b1", { tokens: "9k" }));
    expect(bubbles.get("b1")?.element).toBe(element);
  });

  it("counts the re-push as an update on the bubble", () => {
    const { controller, bubbles } = fixture();
    controller.applyPage(page([subagentRow("b1")]), "replace");
    controller.upsert(subagentRow("b1", { tokens: "9k" }));
    expect(bubbles.get("b1")?.updates).toBe(1);
  });
});

describe("createFeedController: the rolling highlight", () => {
  it("marks the newest user prompt", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("p1", "one")]), "replace");
    expect(
      host
        .querySelector('[data-feed-row="p1"]')
        ?.getAttribute("data-latest-prompt"),
    ).toBe("true");
  });

  it("moves to the newer prompt when one arrives", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("p1", "one")]), "replace");
    controller.upsert(userPromptRow("p2", "two"));
    expect(
      host
        .querySelector('[data-feed-row="p2"]')
        ?.getAttribute("data-latest-prompt"),
    ).toBe("true");
  });

  it("leaves the older prompt unmarked once it has moved", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("p1", "one")]), "replace");
    controller.upsert(userPromptRow("p2", "two"));
    expect(
      host
        .querySelector('[data-feed-row="p1"]')
        ?.hasAttribute("data-latest-prompt"),
    ).toBe(false);
  });

  it("marks nothing on a feed with no prompt at all", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("r")]), "replace");
    expect(host.querySelector("[data-latest-prompt]")).toBeNull();
  });
});

describe("createFeedController: a prompt row's turn flags", () => {
  /** The prompt bubble inside row ID, as the feed drew it. */
  function promptBubble(host: HTMLElement, id: string): HTMLElement {
    const bubble = host.querySelector<HTMLElement>(
      `[data-feed-row="${id}"] .bubble.user`,
    );
    if (bubble === null)
      throw new Error(`no prompt bubble drawn for row ${id}`);
    return bubble;
  }

  it.each([
    ["a working user prompt", () => userPromptRow("p1", "one", "t1", true)],
    ["a user prompt awaiting the user", () => userPromptRow("p1", "one", "t1", true, true)],
    ["a user prompt at rest", () => userPromptRow("p1", "one", "t1", false)],
    ["a working agent prompt", () => agentPromptRow("p1", "Explore", "go", "t1", true)],
    ["an agent prompt awaiting the user", () => agentPromptRow("p1", "Explore", "go", "t1", true, true)],
  ])("draws %s still: no wave marker and no inline animation", (_label, row) => {
    // Arrange
    const { controller, host } = fixture();
    // Act
    controller.applyPage(page([row()]), "replace");
    // Assert
    const bubble = promptBubble(host, "p1");
    expect(isStill(bubble)).toBe(true);
  });

  it("keeps the bubble when the prompt row is re-pushed not working", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("p1", "one", "t1", true)]), "replace");
    const before = promptBubble(host, "p1");
    // Act
    controller.upsert(userPromptRow("p1", "one", "t1", false));
    // Assert
    expect(promptBubble(host, "p1")).toBe(before);
  });

  it("keeps the prompt's text when the prompt row is re-pushed not working", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("p1", "one", "t1", true)]), "replace");
    const body = promptBubble(host, "p1").querySelector(".bubble-body");
    // Act
    controller.upsert(userPromptRow("p1", "one", "t1", false));
    // Assert
    expect(promptBubble(host, "p1").querySelector(".bubble-body")).toBe(body);
  });

  it("keeps the bubble when the prompt row is re-pushed awaiting the user", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("p1", "one", "t1", true)]), "replace");
    const before = promptBubble(host, "p1");
    // Act
    controller.upsert(userPromptRow("p1", "one", "t1", true, true));
    // Assert
    expect(promptBubble(host, "p1")).toBe(before);
  });

  it("keeps an agent prompt's bubble when its row is re-pushed not working", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(page([agentPromptRow("a1", "Explore", "go", "t1", true)]), "replace");
    const before = promptBubble(host, "a1");
    // Act
    controller.upsert(agentPromptRow("a1", "Explore", "go", "t1", false));
    // Assert
    expect(promptBubble(host, "a1")).toBe(before);
  });

  it("logs the flags it adopted in place, naming the feed and the row", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { controller } = fixture();
    controller.applyPage(page([userPromptRow("p1", "one", "t1", true)]), "replace");
    // Act
    controller.upsert(userPromptRow("p1", "one", "t1", false));
    // Assert
    const record = await forwardedRecord(capture, "feed.prompt-flags-adopted");
    expect(record.context).toMatchObject({ feed: "root", row: "p1" });
  });

  it("redraws a re-push that changes more than the flags", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("p1", "one", "t1", true)]), "replace");
    // Act
    controller.upsert(userPromptRow("p1", "one, edited", "t1", false));
    // Assert
    expect(promptBubble(host, "p1").textContent?.includes("one, edited")).toBe(true);
  });
});

describe("createFeedController: following the tail", () => {
  /**
   * A scroll box and a tail owner recording which named cause the feed asked
   * for. Every park records the rows drawn at that moment, so a test can say
   * what was already painted when the feed moved. The follow decision itself is
   * TailFollow's (test/scroll.test.ts); FOLLOWING only says whether this stub's
   * `follow` records a move.
   */
  function scrollStub(following: boolean, host: HTMLElement) {
    const acts: string[] = [];
    const parkedOver: string[][] = [];
    const shifts: number[] = [];
    const box = {
      scrollTop: 0,
      scrollHeight: 1000,
      clientHeight: 100,
      getBoundingClientRect: boxRect,
    };
    const park = (cause: string) => (): void => {
      acts.push(cause);
      parkedOver.push(drawnIds(host));
    };
    const tail = {
      isFollowing: () => following,
      follow: () => {
        if (following) park("follow")();
      },
      promptSent: park("promptSent"),
      initialPlacement: park("initialPlacement"),
      replaceRestore: park("replaceRestore"),
      rolledBack: park("rolledBack"),
      olderRowsFreed: park("olderRowsFreed"),
      prependCompensation: (grown: number) => shifts.push(grown),
    };
    return { box, tail, acts, parkedOver, shifts };
  }

  /** A controller wired to that box. */
  function scrolled(following: boolean, h: Harness = harness()) {
    const host = document.createElement("div");
    document.body.replaceChildren(host);
    const scroll = scrollStub(following, host);
    const controller = createFeedController({
      ctx: h.ctx,
      host,
      feed: "root",
      renderers: stubRenderers(),
      body: defaultBubbleBody,
      revealRow: async () => false,
      bubble: (row) => stubBubble(row),
      bodyContext: {
        ctx: h.ctx,
        arrival: "page",
        feed: "root",
        row: create(FeedRowSchema, {}),
        revealRow: async () => false,
      },
      scroll: { box: scroll.box, tail: scroll.tail as never, hold: inertHold() },
    });
    return { controller, host, ...scroll };
  }

  /**
   * Lay row ID out 400px per row above it, as jsdom lays out nothing: a row's
   * top moves down by 400 for every row that lands above it.
   */
  function layOutByIndex(host: HTMLElement, id: string): HTMLElement {
    const el = host.querySelector<HTMLElement>(`[data-feed-row="${id}"]`);
    if (el === null) throw new Error(`row ${id} is not drawn`);
    el.getBoundingClientRect = () => {
      const index =
        el.parentElement === null
          ? 0
          : [...el.parentElement.children].indexOf(el);
      return { top: 100 + 400 * index } as DOMRect;
    };
    return el;
  }

  it("asks the tail owner to keep a standing follow when a row arrives", () => {
    const { controller, acts } = scrolled(true);
    acts.length = 0;
    controller.upsert(responseRow("r1"));
    expect(acts).toContain("follow");
  });

  it("asks the tail owner to keep a standing follow when older rows land above", () => {
    const { controller, acts } = scrolled(true);
    controller.applyPage(
      page([responseRow("a")], { hasMore: true }),
      "replace",
    );
    acts.length = 0;
    controller.applyPage(
      page([withOrder(responseRow("older"), "a")]),
      "prepend",
    );
    expect(acts).toContain("follow");
  });

  it("places a feed's first page at its tail as initialPlacement", () => {
    // Arrange
    const { controller, acts } = scrolled(false);
    // Act
    controller.applyPage(page([responseRow("a"), responseRow("b")]), "replace");
    // Assert
    expect(acts).toEqual(["initialPlacement"]);
  });

  it("parks at the tail as rolledBack once a rolled-back row is removed", () => {
    // Arrange
    const { controller, acts, parkedOver } = scrolled(false);
    controller.applyPage(page([responseRow("a"), responseRow("b")]), "replace");
    acts.length = 0;
    parkedOver.length = 0;
    // Act
    controller.upsert(rolledBackRow("b"));
    // Assert
    expect(acts).toEqual(["rolledBack"]);
    expect(parkedOver).toEqual([["a"]]);
  });

  it("parks at the tail as olderRowsFreed once a hidden page frees its older rows", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => newestPageAnswer([withOrder(responseRow("k3"), "k3")]) });
    const { controller, acts, parkedOver } = scrolled(false, h);
    controller.applyPage(page(["k1", "k2", "k3", "k4"].map((key) => withOrder(responseRow(key), key))), "replace");
    acts.length = 0;
    parkedOver.length = 0;
    // Act
    await controller.freeOlderThanNewestPage();
    // Assert
    expect([acts, parkedOver]).toEqual([["olderRowsFreed"], [["k3", "k4"]]]);
  });

  it("records the park after a hidden page's trim at debug, with how many rows it freed", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const h = harness({ getFeedPage: () => newestPageAnswer([withOrder(responseRow("k3"), "k3")]) });
    const { controller } = scrolled(false, h);
    controller.applyPage(page(["k1", "k2", "k3", "k4"].map((key) => withOrder(responseRow(key), key))), "replace");
    // Act
    await controller.freeOlderThanNewestPage();
    // Assert
    const record = await forwardedRecord(capture, "feed.unshown-trim-parked");
    expect([record.level.case, record.context]).toMatchObject(["debug", { feed: "root", dropped: 2 }]);
  });

  it("does not park when a hidden page's trim frees nothing", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => newestPageAnswer([withOrder(responseRow("k1"), "k1")]) });
    const { controller, acts } = scrolled(false, h);
    controller.applyPage(page(["k1", "k2"].map((key) => withOrder(responseRow(key), key))), "replace");
    acts.length = 0;
    // Act
    await controller.freeOlderThanNewestPage();
    // Assert
    expect(acts).toEqual([]);
  });

  it("does not park for a removal no rollback made", () => {
    // Arrange
    const { controller, acts } = scrolled(false);
    controller.applyPage(page([responseRow("a"), responseRow("b")]), "replace");
    acts.length = 0;
    // Act
    controller.upsert(removedRow("b"));
    // Assert
    expect(acts).toEqual([]);
  });

  it("lands a later replace at the tail as replaceRestore", () => {
    // Arrange — the feed already painted once; a re-open replaces the page.
    const { controller, acts } = scrolled(false);
    controller.applyPage(page([responseRow("a")]), "replace");
    acts.length = 0;
    // Act
    controller.applyPage(page([responseRow("a"), responseRow("b")]), "replace");
    // Assert — there is no saved spot: a replace lands at the tail.
    expect(acts).toEqual(["replaceRestore"]);
  });

  it("paints the replaced rows before it parks", () => {
    // Arrange
    const { controller, parkedOver } = scrolled(false);
    // Act
    controller.applyPage(page([responseRow("a"), responseRow("b")]), "replace");
    // Assert
    expect(parkedOver).toEqual([["a", "b"]]);
  });

  it("records the park a replace makes", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { controller } = scrolled(false);
    // Act
    controller.applyPage(page([responseRow("a")]), "replace");
    // Assert
    const record = await forwardedRecord(capture, "feed.replace-parked");
    expect(record.context).toMatchObject({
      feed: "root",
      rows: 1,
      first: true,
    });
  });

  it("parks at the tail when a new prompt is drawn while the reader was scrolled up", () => {
    // Arrange
    const { controller, acts } = scrolled(false);
    controller.applyPage(page([responseRow("a")]), "replace");
    acts.length = 0;
    // Act
    controller.upsert(userPromptRow("p", "hi", "t1", true));
    // Assert
    expect(acts).toEqual(["promptSent"]);
  });

  it("paints the new prompt before it parks", () => {
    // Arrange
    const { controller, parkedOver } = scrolled(false);
    controller.applyPage(page([responseRow("a")]), "replace");
    parkedOver.length = 0;
    // Act
    controller.upsert(userPromptRow("p", "hi", "t1", true));
    // Assert
    expect(parkedOver).toEqual([["a", "p"]]);
  });

  it("records the park a new prompt makes", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { controller } = scrolled(false);
    controller.applyPage(page([responseRow("a")]), "replace");
    // Act
    controller.upsert(userPromptRow("p", "hi", "t1", true));
    // Assert
    const record = await forwardedRecord(capture, "feed.sent-prompt-parked");
    expect(record.context).toMatchObject({ feed: "root", row: "p" });
  });

  it("does not re-park on a redraw of a prompt already drawn", () => {
    // Arrange
    const { controller, acts } = scrolled(false);
    controller.applyPage(
      page([userPromptRow("p", "hi", "t1", true)]),
      "replace",
    );
    acts.length = 0;
    // Act
    controller.upsert(userPromptRow("p", "hi, edited", "t1", true));
    // Assert
    expect(acts).not.toContain("promptSent");
  });

  it("does not re-park when a replace redraws a prompt it already drew", async () => {
    // Arrange — the replace's own park stands; the prompt adds none.
    const capture = captureLogRecords("debug");
    const { controller } = scrolled(false);
    controller.upsert(userPromptRow("p", "hi", "t1", true));
    capture.logger.flush();
    await Promise.resolve();
    capture.sent.length = 0;
    // Act
    controller.applyPage(
      page([userPromptRow("p", "hi", "t1", true)]),
      "replace",
    );
    // Assert
    await expect(
      forwardedRecord(capture, "feed.sent-prompt-parked"),
    ).rejects.toThrow();
  });

  it("does not park when a prepend draws a prompt from history", () => {
    // Arrange
    const { controller, acts } = scrolled(false);
    controller.applyPage(
      page([responseRow("a")], { hasMore: true }),
      "replace",
    );
    acts.length = 0;
    // Act
    controller.applyPage(
      page([withOrder(userPromptRow("old", "hi", "t0", true), "a")]),
      "prepend",
    );
    // Assert
    expect(acts).not.toContain("promptSent");
  });

  it("does not park on a turn's terminal re-push of a prompt this feed never drew", () => {
    // Arrange — the prompt scrolled out of the newest page; its turn ends.
    const { controller, acts } = scrolled(false);
    controller.applyPage(page([responseRow("a")]), "replace");
    acts.length = 0;
    // Act
    controller.upsert(userPromptRow("p", "hi", "t1", false));
    // Assert
    expect(acts).not.toContain("promptSent");
  });

  /** The rows whose bubbles were animated with a glide, by row id. */
  function glidedRows(): string[] {
    return animateSpy.mock.contexts
      .map((el) => (el as HTMLElement).closest("[data-feed-row]")?.getAttribute("data-feed-row") ?? "unrowed");
  }

  let animateSpy: MockInstance<Element["animate"]>;
  beforeEach(() => {
    animateSpy = vi.spyOn(Element.prototype, "animate");
  });
  afterEach(() => {
    animateSpy.mockRestore();
  });
  it("glides a newly sent prompt's bubble up into place", () => {
    // Arrange
    const { controller } = scrolled(false);
    controller.applyPage(page([responseRow("a")]), "replace");
    // Act
    controller.upsert(userPromptRow("p", "hi", "t1", true));
    // Assert
    expect(glidedRows()).toEqual(["p"]);
  });

  it("glides the sent prompt's drawn bubble, inside its row", () => {
    // Arrange
    const { controller, host } = scrolled(false);
    controller.applyPage(page([responseRow("a")]), "replace");
    // Act
    controller.upsert(userPromptRow("p", "hi", "t1", true));
    // Assert
    const row = host.querySelector('[data-feed-row="p"]');
    expect(animateSpy.mock.contexts[0]).toBe(row?.firstElementChild);
  });

  it("does not glide a prompt drawn from a page of history", () => {
    // Arrange
    const { controller } = scrolled(false);
    // Act
    controller.applyPage(page([userPromptRow("p", "hi", "t1", true)]), "replace");
    // Assert
    expect(glidedRows()).toEqual([]);
  });

  it("does not glide again on a redraw of a prompt already drawn", () => {
    // Arrange
    const { controller } = scrolled(false);
    controller.upsert(userPromptRow("p", "hi", "t1", true));
    animateSpy.mockClear();
    // Act
    controller.upsert(userPromptRow("p", "hi, edited", "t1", true));
    // Assert
    expect(glidedRows()).toEqual([]);
  });

  it("does not glide a turn's terminal re-push of a prompt this feed never drew", () => {
    // Arrange
    const { controller } = scrolled(false);
    controller.applyPage(page([responseRow("a")]), "replace");
    // Act
    controller.upsert(userPromptRow("p", "hi", "t1", false));
    // Assert
    expect(glidedRows()).toEqual([]);
  });

  it("keeps the reader's content in place when older rows land above it", () => {
    // Arrange — `a` sits 100px down; the older row lands above it.
    const { controller, host, shifts } = scrolled(false);
    controller.applyPage(
      page([responseRow("a")], { hasMore: true }),
      "replace",
    );
    layOutByIndex(host, "a");
    // Act
    controller.applyPage(
      page([withOrder(responseRow("older"), "a")]),
      "prepend",
    );
    // Assert — the view moves down by exactly the 400px that grew above.
    expect(shifts).toEqual([400]);
  });

  it("does not shift when a prepend lands on an empty feed", () => {
    // Arrange
    const { controller, shifts } = scrolled(false);
    controller.applyPage(page([], { hasMore: true }), "replace");
    // Act
    controller.applyPage(
      page([withOrder(responseRow("older"), "a")]),
      "prepend",
    );
    // Assert
    expect(shifts).toEqual([]);
  });

  it("records an error, and does not shift, when a prepend detaches the measured row", async () => {
    // Arrange — a listener that tears the first row out mid-page.
    const capture = captureLogRecords();
    const { controller, host, shifts } = scrolled(false);
    controller.applyPage(
      page([responseRow("a")], { hasMore: true }),
      "replace",
    );
    const a = layOutByIndex(host, "a");
    controller.onChange(() => a.remove());
    // Act
    controller.applyPage(
      page([withOrder(responseRow("older"), "a")]),
      "prepend",
    );
    // Assert
    const record = await forwardedRecord(
      capture,
      "feed.prepend-anchor-detached",
    );
    expect({
      level: record.level.case,
      context: record.context,
      shifts,
    }).toEqual({
      level: "error",
      context: expect.objectContaining({ feed: "root", row: "a" }) as unknown,
      shifts: [],
    });
  });

  /**
   * A LATE ROW LANDING ABOVE THE READER (owner ruling, 2026-09-27). A row whose
   * key sorts between two held rows is inserted just above the later one; when
   * that row started above the viewport, the view shifts by exactly how far it
   * moved, through `prependCompensation` — the one cause every change above the
   * reader already goes through.
   */
  function lateAbove(opts: { following: boolean; boxTop: number }) {
    const fx = scrolled(opts.following);
    fx.box.getBoundingClientRect = () => ({ top: opts.boxTop }) as DOMRect;
    fx.controller.applyPage(
      page([
        withOrder(responseRow("a"), "k10"),
        withOrder(responseRow("b"), "k30"),
      ]),
      "replace",
    );
    layOutByIndex(fx.host, "b");
    fx.acts.length = 0;
    return fx;
  }

  it("keeps the reader's content in place when a late row lands above the viewport", () => {
    // Arrange — `b` sits at 500px, above a viewport whose top is at 1000px.
    const { controller, shifts } = lateAbove({
      following: false,
      boxTop: 1000,
    });
    // Act — a late row whose key sorts between `a` and `b`.
    controller.upsert(withOrder(responseRow("late"), "k20"));
    // Assert — `b` moved down one 400px row, and the view follows it.
    expect(shifts).toEqual([400]);
  });

  it("moves nothing when a late row lands inside the viewport", () => {
    // Arrange — `b` sits at 500px, below a viewport top at 0.
    const { controller, shifts } = lateAbove({ following: false, boxTop: 0 });
    // Act
    controller.upsert(withOrder(responseRow("late"), "k20"));
    // Assert
    expect(shifts).toEqual([]);
  });

  it("keeps a following reader at the tail when a late row lands above", () => {
    // Arrange
    const { controller, acts } = lateAbove({ following: true, boxTop: 1000 });
    // Act
    controller.upsert(withOrder(responseRow("late"), "k20"));
    // Assert — the follow keeps the tail after the row is drawn in its place.
    expect(acts).toEqual(["follow"]);
  });

  it("records an error, and does not shift, when an insert detaches the measured row", async () => {
    // Arrange — a listener that tears the measured row out mid-insert.
    const capture = captureLogRecords();
    const { controller, host, shifts } = lateAbove({
      following: false,
      boxTop: 1000,
    });
    const b = host.querySelector('[data-feed-row="b"]');
    controller.onChange(() => b?.remove());
    // Act
    controller.upsert(withOrder(responseRow("late"), "k20"));
    // Assert
    const record = await forwardedRecord(
      capture,
      "feed.insert-anchor-detached",
    );
    expect({
      level: record.level.case,
      context: record.context,
      shifts,
    }).toEqual({
      level: "error",
      context: expect.objectContaining({ feed: "root", row: "b" }) as unknown,
      shifts: [],
    });
  });
});

/**
 * A THINKING BUBBLE KEEPS ITS FIXED HEIGHT WHEN IT LANDS (owner request,
 * 2026-10-07; one line since 2026-10-08). The daemon re-pushes a thinking row
 * settled once its own final text has arrived; its redraw keeps the same cap, so nothing above the
 * reader changes height and nothing moves. The tail owner is the REAL
 * `TailFollow` over a fake box.
 */
describe("createFeedController: a landed thinking row", () => {
  /** A thinking response row, landed (settled) or still arriving. */
  function thinkingRow(id: string, landed: boolean): FeedRow {
    return create(FeedRowSchema, {
      id: feedId(id),
      order: orderFor(id),
      row: {
        case: "activity",
        value: {
          unit: {
            case: "response",
            value: {
              thinking: true,
              result: {
                case: landed ? "success" : "update",
                value: { prose: { prose: plainProse("weighing") } },
              },
            },
          },
        },
      },
    });
  }

  /** A response renderer stating the cap the real card would draw, and nothing else. */
  function cappedResponse(u: FeedResponse): HTMLElement {
    const el = document.createElement("div");
    el.setAttribute("data-cap-lines", String(responseCapLines(u)));
    return el;
  }

  /**
   * A feed over a 300px viewport, scrolled to 500 by the READER (so no follow
   * stands), holding the arriving thinking row t1.
   */
  function arriving() {
    const h = harness();
    const host = document.createElement("div");
    document.body.replaceChildren(host);
    const box = {
      scrollTop: 0,
      scrollHeight: 2000,
      clientHeight: 300,
      getBoundingClientRect: () => ({ top: 100 }) as DOMRect,
    };
    const tail = new TailFollow(box);
    const controller = createFeedController({
      ctx: h.ctx,
      host,
      feed: "root",
      renderers: stubRenderers({ response: cappedResponse }),
      body: defaultBubbleBody,
      revealRow: async () => false,
      bubble: (row) => stubBubble(row),
      bodyContext: {
        ctx: h.ctx,
        arrival: "page",
        feed: "root",
        row: create(FeedRowSchema, {}),
        revealRow: async () => false,
      },
      scroll: { box, tail, hold: inertHold() },
    });
    controller.applyPage(page([thinkingRow("t1", false)]), "replace");
    tail.onInput("wheel");
    box.scrollTop = 500;
    tail.onScroll();
    return { controller, box, host };
  }

  /** The cap t1's body is drawn at. */
  function capOf(host: HTMLElement): string | null | undefined {
    return host
      .querySelector('[data-feed-row="t1"] [data-cap-lines]')
      ?.getAttribute("data-cap-lines");
  }

  it("keeps the one-line cap it arrived at", () => {
    // Arrange
    const { controller, host } = arriving();
    const before = capOf(host);
    // Act — the daemon re-pushes t1 settled.
    controller.upsert(thinkingRow("t1", true));
    // Assert
    expect([before, capOf(host)]).toEqual(["1", "1"]);
  });

  it("moves nothing under a reader below it", () => {
    // Arrange
    const { controller, box } = arriving();
    // Act
    controller.upsert(thinkingRow("t1", true));
    // Assert
    expect(box.scrollTop).toBe(500);
  });
});

describe("createFeedController: the feed selection", () => {
  /** A response renderer that draws the real `.bubble.assistant` chrome. */
  function assistantResponse(): HTMLElement {
    const el = document.createElement("div");
    el.className = "bubble assistant final-response";
    return el;
  }

  /** A scroll box and tail owner recording the named causes asked for. */
  function selectionScroll(geometry: {
    scrollTop: number;
    scrollHeight: number;
    clientHeight: number;
  }) {
    const acts: string[] = [];
    const shifts: number[] = [];
    const box = {
      ...geometry,
      querySelector: () => null,
      getBoundingClientRect: () => scriptedRect({ height: geometry.clientHeight }),
    };
    const tail = {
      isFollowing: () => false,
      follow: () => undefined,
      selectionEnded: () => acts.push("selectionEnded"),
      selectionMoved: (target: CenterTarget | null) => {
        acts.push("selectionMoved");
        const g = target?.() ?? null;
        if (g !== null) shifts.push(revealCenterDelta(g, box));
      },
      selectionClicked: (row: Element | null, selected: boolean) => {
        const id = row?.getAttribute("data-feed-row") ?? "none";
        const marked = row?.hasAttribute(SELECTED_ROW_ATTRIBUTE) ?? false;
        acts.push(`selectionClicked:${id}:${String(selected)}:${marked ? "marked" : "unmarked"}`);
      },
    };
    return { box, tail, acts, shifts };
  }

  /** A controller drawing assistant bubbles into a recording scroll box. */
  function selecting(
    geometry = { scrollTop: 0, scrollHeight: 1000, clientHeight: 300 },
    withScroll = true,
  ) {
    const watched: Array<{ element: HTMLElement; id: string } | null> = [];
    const selectionVisibility: SelectionVisibility = {
      watch: (row) => {
        watched.push(
          row === null ? null : { element: row.element, id: row.id.value },
        );
      },
      dispose: () => undefined,
    };
    const h = harness();
    const host = document.createElement("div");
    document.body.replaceChildren(host);
    const scroll = selectionScroll(geometry);
    const controller = createFeedController({
      ctx: h.ctx,
      host,
      feed: "root",
      renderers: stubRenderers({ response: assistantResponse }),
      body: defaultBubbleBody,
      revealRow: async () => false,
      bubble: (row) => stubBubble(row),
      bodyContext: {
        ctx: h.ctx,
        arrival: "page",
        feed: "root",
        row: create(FeedRowSchema, {}),
        revealRow: async () => false,
      },
      scroll: withScroll
        ? { box: scroll.box, tail: scroll.tail as never, hold: inertHold() }
        : undefined,
      selectionVisibility,
    });
    return {
      controller,
      host,
      acts: scroll.acts,
      shifts: scroll.shifts,
      watched,
    };
  }

  /** Script a row element's box, which jsdom lays out not at all: TOP down the viewport, HEIGHT tall. */
  function withRowGeometry(el: HTMLElement, top: number, height: number): void {
    el.getBoundingClientRect = () => scriptedRect({ top, height });
  }

  it("recolors the selected final-response bubble blue", () => {
    // Arrange
    const { controller, host } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ response: "r1" }));
    // Assert
    const bubble = host.querySelector('[data-feed-row="r1"] .bubble.assistant');
    expect(bubble?.classList.contains(SELECTED_ENTRY_CLASS)).toBe(true);
  });

  it("puts the selection mark on the card, never on the row's full-width wrapper", () => {
    // Arrange
    const { controller, host } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ response: "r1" }));
    // Assert
    const row = host.querySelector('[data-feed-row="r1"]');
    expect(row?.classList.contains(SELECTED_ENTRY_CLASS)).toBe(false);
  });

  it("carries the selection mark onto a card a push replaced", () => {
    // Arrange — a tool card's push draws a new card element in the old one's place.
    const { controller, host } = selecting();
    controller.upsert(toolCallRow("t1", "running"));
    controller.applySelection(selectionOf({ response: "t1" }));
    const before = host.querySelector(
      '[data-feed-row="t1"]',
    )?.firstElementChild;
    // Act
    controller.upsert(toolCallRow("t1", "returned"));
    // Assert — a different element, still marked.
    const after = host.querySelector('[data-feed-row="t1"]')?.firstElementChild;
    expect([
      after === before,
      after?.classList.contains(SELECTED_ENTRY_CLASS),
    ]).toEqual([false, true]);
  });

  it("marks the selected row's chrome so the feed's own record names it", () => {
    // Arrange
    const { controller, host } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ response: "r1" }));
    // Assert
    const row = host.querySelector('[data-feed-row="r1"]');
    expect(row?.getAttribute(SELECTED_ROW_ATTRIBUTE)).toBe("response");
  });

  it("clears the blue from the previously selected bubble when the selection moves", () => {
    // Arrange
    const { controller, host } = selecting();
    controller.upsert(responseRow("r1"));
    controller.upsert(responseRow("r2"));
    controller.applySelection(selectionOf({ response: "r1" }));
    // Act — C-n moves the selection to the next response.
    controller.applySelection(selectionOf({ response: "r2" }));
    // Assert
    const first = host.querySelector('[data-feed-row="r1"] .bubble.assistant');
    expect(first?.classList.contains(SELECTED_ENTRY_CLASS)).toBe(false);
  });

  it("clears the blue from every bubble when the selection is cleared", () => {
    // Arrange
    const { controller, host } = selecting();
    controller.upsert(responseRow("r1"));
    controller.applySelection(selectionOf({ response: "r1" }));
    // Act — double-escape clears the selection.
    controller.applySelection(selectionOf({ none: "returnToTail" }));
    // Assert
    const bubble = host.querySelector('[data-feed-row="r1"] .bubble.assistant');
    expect(bubble?.classList.contains(SELECTED_ENTRY_CLASS)).toBe(false);
  });

  it("hands a selected row to the tail owner as selectionMoved", () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ response: "r1" }));
    // Assert
    expect(acts).toEqual(["selectionMoved"]);
  });

  it("ends a dismissed selection where the view stands (return_to_tail), as a selection whose row left the viewport", () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    controller.applySelection(selectionOf({ response: "r1" }));
    acts.length = 0;
    // Act
    controller.applySelection(selectionOf({ none: "returnToTail" }));
    // Assert
    expect(acts).toEqual(["selectionEnded"]);
  });

  it("does not move the feed when an empty selection is restated", () => {
    // Arrange — REMOVED TRIGGER: every inactive push used to park the feed,
    // including the one a re-opened stream restates with nothing selected.
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ none: "returnToTail" }));
    // Assert
    expect(acts).toEqual([]);
  });

  it("centers a prompt a linked label reveals", () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ prompt: "r1", viewport: { reveal: "3.1" } }));
    // Assert
    expect(acts).toEqual(["selectionMoved"]);
  });

  it("flashes the entry a linked label reveals, recording a row that draws none", async () => {
    // Arrange — the stub bubble draws no entry, so the flash finds none.
    const capture = captureLogRecords();
    const { controller } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ prompt: "r1", viewport: { reveal: "3.1" } }));
    // Assert
    const record = await forwardedRecord(capture, "feed.entries.flash-absent");
    expect(record.context).toMatchObject({ row: "r1", label: "3.1" });
  });

  it("flashes the entry again when the revealed prompt is already selected, centering nothing", async () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    controller.applySelection(selectionOf({ prompt: "r1", viewport: { reveal: "3.1" } }));
    acts.length = 0;
    const capture = captureLogRecords();
    // Act
    controller.applySelection(selectionOf({ prompt: "r1", viewport: { reveal: "3.2" } }));
    // Assert
    const record = await forwardedRecord(capture, "feed.entries.flash-absent");
    expect([acts, record.context?.label]).toEqual([[], "3.2"]);
  });

  it("centers a response a prompt's entry reveals", () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ response: "r1", viewport: { revealNode: "3.1" } }));
    // Assert
    expect(acts).toEqual(["selectionMoved"]);
  });

  it("centers the subtree of the node a prompt's entry reveals, not its row", () => {
    // Arrange: the row draws a tree whose node 3.1 runs 600-640 in a 300-high feed.
    const { controller, host, shifts } = selecting();
    controller.upsert(responseRow("r1"));
    const row = host.querySelector<HTMLElement>('[data-feed-row="r1"]') as HTMLElement;
    const tree = document.createElement("div");
    tree.className = "mp-tree";
    for (const [node, top] of [["3", 560], ["3.1", 600], ["3.1.1", 620], ["3.2", 700]] as const) {
      const line = document.createElement("div");
      line.className = "mp-line";
      line.setAttribute("data-node", node);
      line.setAttribute("data-label-at", "0ch");
      line.setAttribute("data-text-end", "9ch");
      line.getBoundingClientRect = () => scriptedRect({ top, height: 20 });
      tree.append(line);
    }
    row.append(tree);
    // Act
    controller.applySelection(selectionOf({ response: "r1", viewport: { revealNode: "3.1" } }));
    // Assert: the subtree's top, 600, less half of what the feed shows beside it, (300 - 40) / 2.
    expect(shifts).toEqual([470]);
  });

  it("centers a subtree inside a tall response, not the response", () => {
    // Arrange: a 2000px response from 100, whose node 4.2 runs 1400-1440, in a 300-high view of a 5000px feed.
    const { controller, host, shifts } = selecting({ scrollTop: 0, scrollHeight: 5000, clientHeight: 300 });
    controller.upsert(responseRow("r1"));
    const row = host.querySelector<HTMLElement>('[data-feed-row="r1"]') as HTMLElement;
    withRowGeometry(row, 100, 2000);
    const tree = document.createElement("div");
    tree.className = "mp-tree";
    for (const [node, top] of [["4", 1360], ["4.2", 1400], ["4.2.1", 1420], ["4.3", 1500]] as const) {
      const line = document.createElement("div");
      line.className = "mp-line";
      line.setAttribute("data-node", node);
      line.setAttribute("data-label-at", "0ch");
      line.setAttribute("data-text-end", "9ch");
      line.getBoundingClientRect = () => scriptedRect({ top, height: 20 });
      tree.append(line);
    }
    row.append(tree);
    // Act
    controller.applySelection(selectionOf({ response: "r1", viewport: { revealNode: "4.2" } }));
    // Assert: the subtree's center, 1420, on the view's 150.
    expect(shifts).toEqual([1270]);
  });

  it("centers the entry a linked label reveals, not its prompt", () => {
    // Arrange: a 900px prompt from 200 whose entry 2.1 draws two lines, 700-720 and 720-740.
    const { controller, host, shifts } = selecting({ scrollTop: 0, scrollHeight: 5000, clientHeight: 300 });
    controller.upsert(responseRow("r1"));
    const row = host.querySelector<HTMLElement>('[data-feed-row="r1"]') as HTMLElement;
    withRowGeometry(row, 200, 900);
    for (const top of [700, 720]) {
      const line = document.createElement("div");
      line.className = "mp-entry";
      line.setAttribute("data-entry-label", "2.1");
      line.getBoundingClientRect = () => scriptedRect({ top, height: 20 });
      row.append(line);
    }
    // Act
    controller.applySelection(selectionOf({ response: "r1", viewport: { reveal: "2.1" } }));
    // Assert: the entry's center, 720, on the view's 150.
    expect(shifts).toEqual([570]);
  });

  it("centers the prompt of a revealed entry that is not drawn yet", () => {
    // Arrange
    const { controller, host, shifts } = selecting({ scrollTop: 0, scrollHeight: 5000, clientHeight: 300 });
    controller.upsert(responseRow("r1"));
    withRowGeometry(host.querySelector<HTMLElement>('[data-feed-row="r1"]') as HTMLElement, 1000, 100);
    // Act
    controller.applySelection(selectionOf({ response: "r1", viewport: { reveal: "2.1" } }));
    // Assert
    expect(shifts).toEqual([900]);
  });

  it("centers the row of a revealed node that is not laid out, and records it", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ response: "r1", viewport: { revealNode: "3.1" } }));
    // Assert
    const record = await forwardedRecord(capture, "feed.selection-node-absent");
    expect([acts, record.context]).toEqual([["selectionMoved"], expect.objectContaining({ row: "r1", label: "3.1" })]);
  });

  it("stands the node a prompt's entry reveals for as long as its selection does", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { controller } = selecting();
    controller.upsert(responseRow("r1"));
    controller.applySelection(selectionOf({ response: "r1", viewport: { revealNode: "3.1" } }));
    // Act
    controller.applySelection(selectionOf({ none: "returnToTail" }));
    // Assert
    const records = (await forwardedRecords(capture)).filter((r) => r.operation === "feed.revealed-node.applied");
    expect(records.map((r) => [r.context?.row, r.context?.label])).toEqual([["r1", "3.1"], ["none", "none"]]);
  });

  it("records a reveal of a row this feed has not drawn at DEBUG", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { controller } = selecting();
    // Act
    controller.applySelection(selectionOf({ prompt: "absent", viewport: { reveal: "3.1" } }));
    // Assert
    const record = await forwardedRecord(capture, "feed.selection-reveal-absent");
    expect(record.context).toMatchObject({ row: "absent", label: "3.1" });
  });

  it("does not re-center when the same row is restated", () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    controller.applySelection(selectionOf({ response: "r1" }));
    acts.length = 0;
    // Act
    controller.applySelection(selectionOf({ response: "r1" }));
    // Assert
    expect(acts).toEqual([]);
  });

  it("records a restated selection at DEBUG", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { controller } = selecting();
    // Act
    controller.applySelection(selectionOf({ none: "returnToTail" }));
    // Assert
    const record = await forwardedRecord(capture, "feed.selection-unchanged");
    expect(record.context).toMatchObject({ feed: "root", selected: "none" });
  });

  it("center-scrolls the selected row to the middle of the viewport", () => {
    // Arrange — a 100px row at offset 500 in a 300px viewport over a 1000px
    // feed: centering asks for scrollTop 500 - (300 - 100)/2 = 400.
    const { controller, host, shifts } = selecting();
    controller.upsert(responseRow("r1"));
    const row = host.querySelector<HTMLElement>('[data-feed-row="r1"]');
    withRowGeometry(row as HTMLElement, 500, 100);
    // Act
    controller.applySelection(selectionOf({ response: "r1" }));
    // Assert
    expect(shifts).toEqual([400]);
  });

  it("does not center a row this feed has not drawn", () => {
    // Arrange — no rows drawn.
    const { controller, shifts } = selecting();
    // Act
    controller.applySelection(selectionOf({ response: "gone" }));
    // Assert — nothing is scrolled, and nothing throws.
    expect(shifts).toEqual([]);
  });

  it("records a center this feed has not drawn at DEBUG", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { controller } = selecting();
    // Act
    controller.applySelection(selectionOf({ response: "gone" }));
    // Assert
    const record = await forwardedRecord(
      capture,
      "feed.selection-center-absent",
    );
    expect(record.context).toMatchObject({ feed: "root", row: "gone" });
  });

  it("reports no selection before the daemon pushes one", () => {
    // Arrange
    const { controller } = selecting();
    // Act
    const active = controller.selectionActive();
    // Assert
    expect(active).toBe(false);
  });

  it("reports the selection active once a selected row is pushed", () => {
    // Arrange
    const { controller } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ response: "r1" }));
    // Assert
    expect(controller.selectionActive()).toBe(true);
  });

  it("reports the selection inactive once the daemon pushes none", () => {
    // Arrange
    const { controller } = selecting();
    controller.upsert(responseRow("r1"));
    controller.applySelection(selectionOf({ response: "r1" }));
    // Act
    controller.applySelection(selectionOf({ none: "returnToTail" }));
    // Assert
    expect(controller.selectionActive()).toBe(false);
  });

  it("applies the border even with no scroll box", () => {
    // Arrange — a sub-feed fixture has no scroll box; the border must still land.
    const { controller, host } = selecting(undefined, false);
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ response: "r1" }));
    // Assert
    const bubble = host.querySelector('[data-feed-row="r1"] .bubble.assistant');
    expect(bubble?.classList.contains(SELECTED_ENTRY_CLASS)).toBe(true);
  });

  it("marks a selected prompt's card with the selection mark", () => {
    // Arrange
    const { controller, host } = selecting();
    controller.upsert(userPromptRow("p1", "hello"));
    // Act
    controller.applySelection(selectionOf({ prompt: "p1" }));
    // Assert
    const card = host.querySelector('[data-feed-row="p1"]')?.firstElementChild;
    expect([
      card?.getAttribute("data-role"),
      card?.classList.contains(SELECTED_ENTRY_CLASS),
    ]).toEqual(["prompt", true]);
  });

  it("names a selected prompt's kind on its row", () => {
    // Arrange
    const { controller, host } = selecting();
    controller.upsert(userPromptRow("p1", "hello"));
    // Act
    controller.applySelection(selectionOf({ prompt: "p1" }));
    // Assert
    const row = host.querySelector('[data-feed-row="p1"]');
    expect(row?.getAttribute(SELECTED_ROW_ATTRIBUTE)).toBe("prompt");
  });

  it("moves the mark off a response when the selection moves to a prompt", () => {
    // Arrange
    const { controller, host } = selecting();
    controller.upsert(responseRow("r1"));
    controller.upsert(userPromptRow("p1", "hello"));
    controller.applySelection(selectionOf({ response: "r1" }));
    // Act — C-S-p replaces a selected response with the newest prompt.
    controller.applySelection(selectionOf({ prompt: "p1" }));
    // Assert
    const bubble = host.querySelector('[data-feed-row="r1"] .bubble.assistant');
    expect(bubble?.classList.contains(SELECTED_ENTRY_CLASS)).toBe(false);
  });

  it("centers again each time the selection moves to a new row", () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    controller.upsert(userPromptRow("p1", "hello"));
    controller.applySelection(selectionOf({ response: "r1" }));
    acts.length = 0;
    // Act
    controller.applySelection(selectionOf({ prompt: "p1" }));
    // Assert
    expect(acts).toEqual(["selectionMoved"]);
  });

  it("holds the feed under a clicked selection, centering nothing", () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ response: "r1", viewport: "hold" }));
    // Assert -- the hold is taken before the row is marked.
    expect(acts).toEqual(["selectionClicked:r1:true:unmarked"]);
  });

  it("holds the feed under a click that moves the selection to another row", () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    controller.upsert(userPromptRow("p1", "hello"));
    controller.applySelection(selectionOf({ response: "r1" }));
    acts.length = 0;
    // Act
    controller.applySelection(selectionOf({ prompt: "p1", viewport: "hold" }));
    // Assert
    expect(acts).toEqual(["selectionClicked:p1:true:unmarked"]);
  });

  it("holds the feed under a click on the selected bubble that ends the selection", () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    controller.applySelection(selectionOf({ response: "r1", viewport: "hold" }));
    acts.length = 0;
    // Act
    controller.applySelection(selectionOf({ none: "hold" }));
    // Assert -- held on the row the click deselected, while it is still marked.
    expect(acts).toEqual(["selectionClicked:r1:false:marked"]);
  });

  it("moves nothing when a clicked selection is restated", () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    controller.applySelection(selectionOf({ response: "r1", viewport: "hold" }));
    acts.length = 0;
    // Act
    controller.applySelection(selectionOf({ response: "r1", viewport: "hold" }));
    // Assert
    expect(acts).toEqual([]);
  });

  it("moves nothing when a deselecting click is restated with nothing selected", () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ none: "hold" }));
    // Assert
    expect(acts).toEqual([]);
  });

  it("refuses a selected row with no viewport as a malformed view", () => {
    // Arrange
    const { controller } = selecting();
    controller.upsert(responseRow("r1"));
    const bare = create(FeedSelectionSchema, {
      selection: { case: "response", value: { row: feedId("r1") } },
    });
    // Act / Assert
    expect(() => controller.applySelection(bare)).toThrow(MalformedView);
  });

  it("refuses a selected row whose viewport names no arm as a malformed view", () => {
    // Arrange
    const { controller } = selecting();
    controller.upsert(responseRow("r1"));
    const bare = create(FeedSelectionSchema, {
      selection: { case: "response", value: { row: feedId("r1"), viewport: {} } },
    });
    // Act / Assert
    expect(() => controller.applySelection(bare)).toThrow(MalformedView);
  });

  it("stays where the reader is when the selection ends with stay", () => {
    // Arrange
    const { controller, acts } = selecting();
    controller.upsert(responseRow("r1"));
    controller.applySelection(selectionOf({ response: "r1" }));
    acts.length = 0;
    // Act — the selected row left the viewport.
    controller.applySelection(selectionOf({ none: "stay" }));
    // Assert — no park, no centering: only the hold-off ends.
    expect(acts).toEqual(["selectionEnded"]);
  });

  it("drops the mark when the selection ends with stay", () => {
    // Arrange
    const { controller, host } = selecting();
    controller.upsert(responseRow("r1"));
    controller.applySelection(selectionOf({ response: "r1" }));
    // Act
    controller.applySelection(selectionOf({ none: "stay" }));
    // Assert
    const bubble = host.querySelector('[data-feed-row="r1"] .bubble.assistant');
    expect(bubble?.classList.contains(SELECTED_ENTRY_CLASS)).toBe(false);
  });

  it("does not move the feed when stay is restated with nothing selected", () => {
    // Arrange
    const { controller, acts } = selecting();
    // Act
    controller.applySelection(selectionOf({ none: "stay" }));
    // Assert
    expect(acts).toEqual([]);
  });

  it("points the left-view watch at the selected row", () => {
    // Arrange
    const { controller, host, watched } = selecting();
    controller.upsert(responseRow("r1"));
    // Act
    controller.applySelection(selectionOf({ response: "r1" }));
    // Assert
    const row = host.querySelector('[data-feed-row="r1"]');
    expect(watched.at(-1)).toEqual({ element: row, id: "r1" });
  });

  it("stops the left-view watch when nothing is selected", () => {
    // Arrange
    const { controller, watched } = selecting();
    controller.upsert(responseRow("r1"));
    controller.applySelection(selectionOf({ response: "r1" }));
    // Act
    controller.applySelection(selectionOf({ none: "returnToTail" }));
    // Assert
    expect(watched.at(-1)).toBeNull();
  });

  it("watches nothing for a selected row this feed has not drawn", () => {
    // Arrange
    const { controller, watched } = selecting();
    // Act
    controller.applySelection(selectionOf({ prompt: "gone" }));
    // Assert
    expect(watched).toEqual([null]);
  });

  it("refuses a selection with no arm set as a malformed view", () => {
    // Arrange
    const { controller } = selecting();
    // Act / Assert
    expect(() =>
      controller.applySelection(create(FeedSelectionSchema, {})),
    ).toThrow(MalformedView);
  });

  it("refuses an empty selection with no viewport set as a malformed view", () => {
    // Arrange
    const { controller } = selecting();
    const bare = create(FeedSelectionSchema, {
      selection: { case: "none", value: {} },
    });
    // Act / Assert
    expect(() => controller.applySelection(bare)).toThrow(MalformedView);
  });
});

describe("createFeedController: lookups and disposal", () => {
  it("finds a row's element by its id", () => {
    const { controller } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    expect(controller.findRowElement(feedId("a"))).not.toBeNull();
  });

  it("answers null for a row this feed does not hold", () => {
    const { controller } = fixture();
    expect(controller.findRowElement(feedId("nope"))).toBeNull();
  });

  it("reports the rows in order for a body renderer", () => {
    const { controller } = fixture();
    controller.applyPage(page([responseRow("a"), responseRow("b")]), "replace");
    expect(controller.rows().map((row) => row.id?.value)).toEqual(["a", "b"]);
  });

  it("keeps merge tabs in the rows, since the merge body consumes them there", () => {
    const { controller } = fixture();
    controller.applyPage(page([mergeTabRow("t")]), "replace");
    expect(controller.rows()).toHaveLength(1);
  });

  it("empties its host on dispose", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    controller.dispose();
    expect(host.children).toHaveLength(0);
  });
});

/** A row carrying ARM, built straight onto the generated schema. */
function rowWith(
  id: string,
  arm: MessageInitShape<typeof FeedRowSchema>["row"],
): FeedRow {
  return create(FeedRowSchema, {
    id: feedId(id),
    order: orderFor(id),
    row: arm,
  });
}

function unknownArmRow(id: string): FeedRow {
  const row = create(FeedRowSchema, { id: feedId(id), order: orderFor(id) });
  // A wire arm no build knows, past the generated union.
  (row as { row: unknown }).row = { case: "surprise", value: {} };
  return row;
}

/** A row carrying one activity UNIT. */
function unitRow(id: string, unit: unknown): FeedRow {
  return create(FeedRowSchema, {
    id: feedId(id),
    order: orderFor(id),
    row: { case: "activity", value: { unit: unit as never } },
  });
}

describe("createFeedController: every row arm reaches its own drawing", () => {
  /** Each arm of `FeedRow.row` the ordinary row path draws, and its mark. */
  const ARMS: ReadonlyArray<
    [string, MessageInitShape<typeof FeedRowSchema>["row"], string]
  > = [
    [
      "agentPrompt",
      {
        case: "agentPrompt",
        value: {
          address: sentTo("Explore"),
          body: {
            blocks: [{ block: { case: "text", value: { prose: plainProse("go") } } }],
          },
        },
      },
      ".prompt-agent",
    ],
    [
      "turnEnded",
      {
        case: "turnEnded",
        value: { endedAtMs: 1n, outcome: { case: "concluded", value: {} } },
      },
      "[data-arm='concluded']",
    ],
    [
      "separation",
      {
        case: "separation",
        value: {
          label: { text: "context cleared" },
          kind: { case: "cleared", value: {} },
        },
      },
      ".sep-label",
    ],
    [
      "detachedShell",
      { case: "detachedShell", value: { shell: {} } },
      ".stub-shell",
    ],
    ["permission", { case: "permission", value: {} }, ".stub-permission"],
    ["question", { case: "question", value: {} }, ".stub-question"],
    ["coldGate", { case: "coldGate", value: {} }, ".stub-coldGate"],
    ["commandPanel", { case: "commandPanel", value: {} }, ".stub-commandPanel"],
    [
      "commandRefused",
      { case: "commandRefused", value: {} },
      ".stub-commandRefused",
    ],
  ];

  it.each(ARMS)("draws the %s arm", (name, arm, mark) => {
    // Arrange / Act
    const { controller, host } = fixture();
    controller.applyPage(page([rowWith(name, arm)]), "replace");
    // Assert
    expect(
      host.querySelector(`[data-feed-row="${name}"] ${mark}`),
    ).not.toBeNull();
  });

  it("refuses a row arm this build does not know", () => {
    const { controller, h } = fixture();
    controller.applyPage(page([unknownArmRow("x")]), "replace");
    expect(h.sink.reported).toEqual(["frameUndecodable"]);
  });

  it("names FeedRow.row as the path of an unknown arm's refusal", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([unknownArmRow("x")]), "replace");
    expect(host.querySelector(".row-malformed")?.textContent).toContain(
      "FeedRow.row",
    );
  });

  it("refuses a detached subagent that reached the ordinary row path", () => {
    // Arrange: a plain row takes the id first, so no bubble is built for it.
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("b1")]), "replace");
    // Act: the same id is re-pushed as a detached bubble row.
    controller.upsert(subagentRow("b1", { detached: true }));
    // Assert
    expect(host.querySelector(".row-malformed")?.textContent).toContain(
      "FeedRow.row.detached_subagent",
    );
  });
});

describe("createFeedController: every activity unit reaches its own renderer", () => {
  const UNITS: ReadonlyArray<[string, unknown, string]> = [
    [
      "simpleToolCall",
      { case: "simpleToolCall", value: {} },
      ".stub-simpleToolCall",
    ],
    ["skill", { case: "skill", value: {} }, ".stub-skill"],
    ["hook", { case: "hook", value: {} }, ".stub-hook"],
    ["artifact", { case: "artifact", value: {} }, ".stub-artifact"],
    ["plan", { case: "plan", value: {} }, ".stub-plan"],
    ["findings", { case: "findings", value: {} }, ".stub-findings"],
    [
      "subagentResult",
      { case: "subagentResult", value: {} },
      ".stub-subagentResult",
    ],
    ["fixGate", { case: "fixGate", value: {} }, ".stub-fixGate"],
  ];

  it.each(UNITS)("draws the %s unit", (name, unit, mark) => {
    const { controller, host } = fixture();
    controller.applyPage(page([unitRow(name, unit)]), "replace");
    expect(
      host.querySelector(`[data-feed-row="${name}"] ${mark}`),
    ).not.toBeNull();
  });

  it("refuses an activity unit this build does not know", () => {
    const { controller, host } = fixture();
    const row = unitRow("x", { case: "response", value: {} });
    // A wire arm no build knows: set past the generated union, which is exactly
    // what a newer daemon's field number looks like once it is decoded.
    (row.row.value as { unit: unknown }).unit = { case: "surprise", value: {} };
    controller.applyPage(page([row]), "replace");
    expect(host.querySelector(".row-malformed")?.textContent).toContain(
      "FeedTurnActivity.unit",
    );
  });

  it("refuses a subagent unit that reached the ordinary row path", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("b1")]), "replace");
    controller.upsert(subagentRow("b1"));
    expect(host.querySelector(".row-malformed")?.textContent).toContain(
      "FeedTurnActivity.unit.subagent",
    );
  });

  it("refuses a merge unit that reached the ordinary row path", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("m1")]), "replace");
    controller.upsert(mergeRow("m1"));
    expect(host.querySelector(".row-malformed")?.textContent).toContain(
      "FeedTurnActivity.unit.merge",
    );
  });

  it("stamps no unit on an activity row whose unit is unset", () => {
    const { controller, host } = fixture();
    controller.applyPage(
      page([
        create(FeedRowSchema, {
          id: feedId("x"),
          order: orderFor("x"),
          row: { case: "activity", value: {} },
        }),
      ]),
      "replace",
    );
    expect(
      host.querySelector('[data-feed-row="x"]')?.hasAttribute("data-unit"),
    ).toBe(false);
  });

  it("stamps a row with no arm at all as malformed rather than dropping it", () => {
    const { controller, host } = fixture();
    controller.upsert(
      create(FeedRowSchema, { id: feedId("x"), order: orderFor("x") }),
    );
    expect(
      host.querySelector('[data-feed-row="x"]')?.getAttribute("data-row-kind"),
    ).toBe("malformed");
  });
});

describe("createFeedController: the page's own arms", () => {
  it("refuses a page result arm this build does not know", () => {
    const { controller } = fixture();
    const bad = page([]);
    (bad as { result: unknown }).result = { case: "surprise", value: {} };
    expect(() => controller.applyPage(bad, "replace")).toThrow(MalformedView);
  });

  it("refuses a page error whose evidence arm this build does not know", () => {
    const { controller } = fixture();
    const bad = create(FeedPageSchema, {
      result: {
        case: "error",
        value: {
          headline: { text: "x", tone: "red" },
          kind: { case: "historyReplayTruncated", value: { reason: "r" } },
        },
      },
    });
    (bad.result.value as { kind: unknown }).kind = {
      case: "surprise",
      value: {},
    };
    expect(() => controller.applyPage(bad, "replace")).toThrow(MalformedView);
  });
});

describe("createFeedController: mirroring the card's state onto the chrome", () => {
  /** A response renderer whose card states STATE, or states nothing. */
  function stating(state: string | null) {
    return {
      response: (): HTMLElement => {
        const el = document.createElement("div");
        el.className = "stub-response";
        if (state !== null) el.setAttribute("data-state", state);
        return el;
      },
    };
  }

  it("copies the card's state up onto the row chrome", () => {
    const { controller, host } = fixture(
      harness(),
      {},
      { renderers: stating("running") },
    );
    controller.applyPage(page([responseRow("a")]), "replace");
    expect(
      host.querySelector('[data-feed-row="a"]')?.getAttribute("data-state"),
    ).toBe("running");
  });

  it("states nothing on the chrome when the card states nothing", () => {
    const { controller, host } = fixture(
      harness(),
      {},
      { renderers: stating(null) },
    );
    controller.applyPage(page([responseRow("a")]), "replace");
    expect(
      host.querySelector('[data-feed-row="a"]')?.hasAttribute("data-state"),
    ).toBe(false);
  });
});

describe("createFeedController: the reader's expansions survive a redraw", () => {
  /** A response renderer whose whole card is a capped, card-level fold. */
  function foldingCard(): Partial<Parameters<typeof stubRenderers>[0]> {
    return {
      response: () => {
        const el = document.createElement("div");
        el.className = "stub-response tool-fold";
        return el;
      },
    };
  }

  it("keeps a card-level fold the reader opened across a re-push of the row", () => {
    // Arrange: the row is drawn, and the reader opens its fold.
    const { controller, host } = fixture(
      harness(),
      {},
      { renderers: foldingCard() },
    );
    controller.applyPage(page([responseRow("a")]), "replace");
    host.querySelector<HTMLElement>(".tool-fold")?.classList.add("expanded");
    // Act: the daemon re-pushes the SAME row — the upsert path.
    controller.upsert(responseRow("a"));
    // Assert: R2 — a push states the INITIAL fold and never un-toggles.
    expect(
      host.querySelector(".tool-fold")?.classList.contains("expanded"),
    ).toBe(true);
  });

  it("leaves a fold the reader never opened collapsed across a re-push", () => {
    // Arrange
    const { controller, host } = fixture(
      harness(),
      {},
      { renderers: foldingCard() },
    );
    controller.applyPage(page([responseRow("a")]), "replace");
    // Act
    controller.upsert(responseRow("a"));
    // Assert
    expect(
      host.querySelector(".tool-fold")?.classList.contains("expanded"),
    ).toBe(false);
  });
});

describe("createFeedController: a feed that is not the root", () => {
  it("names the feed it draws by its own id", () => {
    const { host } = fixture(
      harness(),
      {},
      { feed: create(FeedIdSchema, { value: "b1" }) },
    );
    expect(host.getAttribute("data-feed")).toBe("b1");
  });

  it("walks THAT feed, addressing the page request to its id", async () => {
    // Arrange
    const h = harness();
    const { controller, host } = fixture(
      h,
      {},
      { feed: create(FeedIdSchema, { value: "b1" }) },
    );
    controller.applyPage(
      page([responseRow("a")], { hasMore: true }),
      "replace",
    );
    // Act
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    // Assert
    expect(h.calls.getFeedPage[0]?.feed?.value).toBe("b1");
  });
});

describe("createFeedController: the bubbles it holds", () => {
  it("reports the bubbles on this feed, for the reveal walk", () => {
    const { controller, bubbles } = fixture();
    controller.applyPage(
      page([subagentRow("b1"), responseRow("r1")]),
      "replace",
    );
    expect(controller.bubbles()).toEqual([bubbles.get("b1")]);
  });

  it("reports none on a feed with no bubble row", () => {
    const { controller } = fixture();
    controller.applyPage(page([responseRow("r1")]), "replace");
    expect(controller.bubbles()).toEqual([]);
  });
});

describe("createFeedController: what a body renderer reads", () => {
  it("hands the body renderer the trail the page came with", () => {
    // Arrange / Act
    const { controller } = fixture();
    controller.applyPage(
      page([responseRow("a")], {
        crumbs: [
          create(FeedBreadcrumbSchema, { target: feedId("o"), label: "outer" }),
        ],
      }),
      "replace",
    );
    // Assert
    expect(controller.breadcrumbs().map((crumb) => crumb.label)).toEqual([
      "outer",
    ]);
  });

  it("exposes the view a body renderer draws from", () => {
    const { controller } = fixture();
    controller.applyPage(page([responseRow("a")]), "replace");
    expect(
      controller
        .view()
        .rows()
        .map((row) => row.id?.value),
    ).toEqual(["a"]);
  });
});

/**
 * HOW A ROW ARRIVED rides every draw of it (RowContext.arrival): a row placed
 * by a page is "page" for its life, one first placed by a live push "push", so
 * a card types its title out only for a row new to a reader (title-reveal.ts).
 */
describe("createFeedController: how a row arrived", () => {
  /** A fixture whose tool card renderer records the arrival of every draw. */
  function recording(): { controller: FeedController; arrivals: string[] } {
    const arrivals: string[] = [];
    const { controller } = fixture(harness(), {}, {
      renderers: {
        simpleToolCall: (_u, rc) => {
          arrivals.push(rc.arrival);
          return document.createElement("div");
        },
      },
    });
    return { controller, arrivals };
  }

  it("draws a row a page placed as arrived by page", () => {
    // Arrange
    const { controller, arrivals } = recording();
    // Act
    controller.applyPage(page([toolCallRow("t", "running")]), "replace");
    // Assert
    expect(arrivals).toEqual(["page"]);
  });

  it("draws a row a live push placed as arrived by push", () => {
    // Arrange
    const { controller, arrivals } = recording();
    controller.applyPage(page([]), "replace");
    // Act
    controller.upsert(toolCallRow("t", "running"));
    // Assert
    expect(arrivals).toEqual(["push"]);
  });

  it("keeps a paged row's arrival through a later push of it", () => {
    // Arrange
    const { controller, arrivals } = recording();
    controller.applyPage(page([toolCallRow("t", "running")]), "replace");
    // Act
    controller.upsert(toolCallRow("t", "returned"));
    // Assert
    expect(arrivals).toEqual(["page", "page"]);
  });

  it("keeps a pushed row's arrival through a later push of it", () => {
    // Arrange
    const { controller, arrivals } = recording();
    controller.applyPage(page([]), "replace");
    controller.upsert(toolCallRow("t", "running"));
    // Act
    controller.upsert(toolCallRow("t", "returned"));
    // Assert
    expect(arrivals).toEqual(["push", "push"]);
  });

  it("builds a pushed bubble row's bubble as arrived by push", () => {
    // Arrange
    const arrivals: string[] = [];
    const { controller } = fixture(harness(), {}, { onBubble: (_row, rc) => arrivals.push(rc.arrival) });
    controller.applyPage(page([subagentRow("b0")]), "replace");
    // Act
    controller.upsert(subagentRow("b1"));
    // Assert
    expect(arrivals).toEqual(["page", "push"]);
  });
});

describe("createFeedController: drawing and disposal edges", () => {
  it("refuses to draw a row it does not hold", () => {
    const { controller } = fixture();
    expect(() => controller.drawRow(responseRow("nope"))).toThrow(
      /unheld row nope/,
    );
  });

  it("disposes each bubble exactly once, however often dispose is called", () => {
    // Arrange
    const { controller, bubbles } = fixture();
    controller.applyPage(page([subagentRow("b1")]), "replace");
    let disposals = 0;
    const bubble = bubbles.get("b1")!;
    const inner = bubble.dispose.bind(bubble);
    bubble.dispose = () => {
      disposals += 1;
      inner();
    };
    // Act
    controller.dispose();
    controller.dispose();
    // Assert
    expect(disposals).toBe(1);
  });
});

describe("createFeedController: a failure that is not a malformed view", () => {
  it("lets a renderer's own crash out rather than drawing it as an unreadable row", () => {
    // Arrange: a renderer that fails for a reason the schema has nothing to do
    // with. Only a MalformedView costs one row; anything else is this build's
    // bug and must not be disguised as bad data.
    const { controller } = fixture(
      harness(),
      {},
      {
        renderers: {
          response: () => {
            throw new TypeError("the renderer is broken");
          },
        },
      },
    );
    // Act / Assert
    expect(() =>
      controller.applyPage(page([responseRow("a")]), "replace"),
    ).toThrow("the renderer is broken");
  });
});

describe("createFeedController: the walk's refusal does not accumulate", () => {
  it("drops the previous walk's refusal when the control is used again", async () => {
    // Arrange: a daemon that refuses every walk.
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, {
          result: { case: "error", value: {} },
        }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(
      page([responseRow("a")], { hasMore: true }),
      "replace",
    );
    // Act: two refused walks in a row.
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    // Assert: one refusal stands, not two.
    expect(host.querySelectorAll(".refusal")).toHaveLength(1);
  });
});

/** An older page (older pages remaining above it) the test answers when it chooses. */
function heldPage() {
  let answer: (rows: readonly FeedRow[]) => void = () => undefined;
  const h = harness({
    getFeedPage: () =>
      new Promise((resolve) => {
        answer = (rows) =>
          resolve(create(GetFeedPageResponseSchema, { result: { case: "success", value: page(rows, { hasMore: true }) } }));
      }),
  });
  return { h, answer: (rows: readonly FeedRow[]) => answer(rows) };
}

// THE WALK CONTROL LOADS ITS PAGE ON SIGHT, AND SPINS WHILE IT LOADS
// (walk-control.ts): scrolling "load previous page" into view asks for the page,
// and the pill gives way to a spinner until the page lands.
describe("createFeedController: the walk control on sight", () => {
  /** The feed's control, which the page in each case offers. */
  const controlOf = (host: HTMLElement): HTMLElement & { disabled: boolean } => {
    const control = host.querySelector<HTMLElement & { disabled: boolean }>("[data-load-more]");
    if (control === null) throw new Error("the feed offers no walk control");
    return control;
  };

  it("asks for the older page when the control comes into view", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, { result: { case: "success", value: page([withOrder(responseRow("older"), "a")]) } }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");

    // Act
    fireIntersection(controlOf(host), true);
    await settle();

    // Assert
    expect({ asks: h.calls.getFeedPage.map((a) => a.page.case), drawn: drawnIds(host) }).toEqual({
      asks: ["olderThan"],
      drawn: ["older", "a"],
    });
  });

  it("asks for nothing when the control leaves the view", async () => {
    // Arrange
    const { h, answer } = heldPage();
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");

    // Act
    fireIntersection(controlOf(host), false);
    await settle();
    answer([]);

    // Assert
    expect(h.calls.getFeedPage).toEqual([]);
  });

  it("turns the spinner while the page loads", async () => {
    // Arrange
    const { h, answer } = heldPage();
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");

    // Act
    fireIntersection(controlOf(host), true);
    await settle();

    // Assert
    const control = controlOf(host);
    expect({
      loading: control.hasAttribute(WALK_LOADING_ATTRIBUTE),
      spinner: control.querySelector(`.${WALK_SPINNER_CLASS}`) !== null,
      text: control.textContent,
      disabled: control.disabled,
    }).toEqual({ loading: true, spinner: true, text: "", disabled: true });
    answer([]);
    await settle();
  });

  it("asks once for a control sighted again while its page loads", async () => {
    // Arrange
    const { h, answer } = heldPage();
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    fireIntersection(controlOf(host), true);
    await settle();

    // Act
    fireIntersection(controlOf(host), true);
    await settle();

    // Assert
    expect(h.calls.getFeedPage).toHaveLength(1);
    answer([]);
    await settle();
  });

  it("rests the spinner once the page lands", async () => {
    // Arrange
    const { h, answer } = heldPage();
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    fireIntersection(controlOf(host), true);
    await settle();

    // Act
    answer([withOrder(responseRow("older"), "a")]);
    await settle();

    // Assert
    const control = controlOf(host);
    expect({ loading: control.hasAttribute(WALK_LOADING_ATTRIBUTE), text: control.textContent, disabled: control.disabled }).toEqual({
      loading: false,
      text: "",
      disabled: false,
    });
  });

  it("rests the spinner when the page is refused", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => create(GetFeedPageResponseSchema, { result: { case: "error", value: {} } }) });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");

    // Act
    fireIntersection(controlOf(host), true);
    await settle();

    // Assert
    expect({ loading: controlOf(host).hasAttribute(WALK_LOADING_ATTRIBUTE), refusal: host.querySelector(".refusal")?.getAttribute("data-arm") }).toEqual({
      loading: false,
      refusal: "error",
    });
  });

  it("re-asks the observer where the control is once a page lands", async () => {
    // Arrange
    const { h, answer } = heldPage();
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    const control = controlOf(host);
    fireIntersection(control, true);
    await settle();
    const observe = vi.spyOn(globalThis.IntersectionObserver.prototype, "observe");

    // Act
    answer([withOrder(responseRow("older"), "a")]);
    await settle();

    // Assert
    expect(observe.mock.calls.filter(([el]) => el === control)).toHaveLength(1);
    observe.mockRestore();
  });

  it("does not re-ask the observer after a refused page, so a refusing daemon is not asked in a loop", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => create(GetFeedPageResponseSchema, { result: { case: "error", value: {} } }) });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    const control = controlOf(host);
    const observe = vi.spyOn(globalThis.IntersectionObserver.prototype, "observe");

    // Act
    fireIntersection(control, true);
    await settle();

    // Assert
    expect(observe.mock.calls.filter(([el]) => el === control)).toEqual([]);
    observe.mockRestore();
  });

  it("does not re-ask the observer after an older page that served no row, so a daemon with no source is not asked in a loop", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () => create(GetFeedPageResponseSchema, { result: { case: "success", value: page([], { hasMore: true }) } }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    const control = controlOf(host);
    const observe = vi.spyOn(globalThis.IntersectionObserver.prototype, "observe");

    // Act
    fireIntersection(control, true);
    await settle();

    // Assert
    expect(observe.mock.calls.filter(([el]) => el === control)).toEqual([]);
    observe.mockRestore();
  });

  it("records an older page that served no row", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () => create(GetFeedPageResponseSchema, { result: { case: "success", value: page([], { hasMore: true }) } }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    const capture = captureLogRecords();

    // Act
    fireIntersection(controlOf(host), true);
    await settle();

    // Assert
    const record = await forwardedRecord(capture, "feed.load-older-empty");
    expect(record.context).toMatchObject({ edge: "hasMore" });
  });

  it("asks again when the reader clicks the control after an older page served no row", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () => create(GetFeedPageResponseSchema, { result: { case: "success", value: page([], { hasMore: true }) } }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    fireIntersection(controlOf(host), true);
    await settle();

    // Act
    controlOf(host).click();
    await settle();

    // Assert
    expect(h.calls.getFeedPage).toHaveLength(2);
  });

  it("drops the rows an older page's loads retired before placing its rows", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, {
          result: { case: "success", value: page([withOrder(responseRow("older"), "a")], { hasMore: true, removed: ["gap"] }) },
        }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a"), responseRow("gap")], { hasMore: true }), "replace");

    // Act
    fireIntersection(controlOf(host), true);
    await settle();

    // Assert
    expect([host.querySelector('[data-feed-row="gap"]'), host.querySelector('[data-feed-row="older"]') !== null]).toEqual([null, true]);
  });

  it("places a page whose removals name rows this feed does not hold", () => {
    // Arrange
    const { controller, host } = fixture();

    // Act
    controller.applyPage(page([responseRow("a")], { hasMore: true, removed: ["absent"] }), "replace");

    // Assert
    expect(host.querySelector('[data-feed-row="a"]')).not.toBeNull();
  });

  it("re-asks the observer once a compaction's re-anchor lands", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, { result: { case: "success", value: page([separationRow("cut")], { hasMore: true }) } }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    const control = controlOf(host);
    const observe = vi.spyOn(globalThis.IntersectionObserver.prototype, "observe");

    // Act
    controller.upsert(separationRow("cut"));
    await settle();

    // Assert
    expect(observe.mock.calls.filter(([el]) => el === control)).toHaveLength(1);
    observe.mockRestore();
  });

  it("stops watching the control once the feed disposes", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    const control = controlOf(host);

    // Act
    controller.dispose();

    // Assert
    expect(() => fireIntersection(control, true)).toThrow(/no IntersectionObserver/);
  });
});

// A TURN'S EARLIER STEPS ON AN OLDER PAGE ARE A LOADING STATE (rows/earlier-
// steps.ts): the row's spinner is a face of the feed's walk, asking for the
// older page on sight, turning while it loads, and resting beside its refusal.
// THE FEED HOLDS STILL WHILE IT WALKS (scroll.ts createWalkHold, owner request
// 2026-11-21): the hold begins when a page is asked for and ends only once
// that page has settled, after the prepend's compensation has kept the
// reader's place, so a flick's momentum never carries on into the new rows.
describe("createFeedController: the walk holds the feed still", () => {
  /** A hold and a tail owner recording, in one list, what the walk asked of each. */
  function recorded() {
    const acts: string[] = [];
    const hold: WalkHold = {
      begin: () => acts.push("begin"),
      end: () => acts.push("end"),
      dispose: () => acts.push("dispose"),
    };
    const tail = {
      isFollowing: () => false,
      follow: () => undefined,
      initialPlacement: () => undefined,
      replaceRestore: () => undefined,
      prependCompensation: () => acts.push("compensate"),
    };
    const box = { scrollTop: 0, scrollHeight: 1000, clientHeight: 100, getBoundingClientRect: boxRect };
    return { acts, scroll: { box, tail: tail as never, hold } };
  }

  it("begins the hold when the control asks for the older page", async () => {
    // Arrange
    const { h } = heldPage();
    const { acts, scroll } = recorded();
    const { controller, host } = fixture(h, {}, { scroll });
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    acts.length = 0;

    // Act
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();

    // Assert
    expect(acts).toEqual(["begin"]);
  });

  it("ends the hold only after the landed page kept the reader's place", async () => {
    // Arrange
    const { h, answer } = heldPage();
    const { acts, scroll } = recorded();
    const { controller, host } = fixture(h, {}, { scroll });
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    acts.length = 0;

    // Act
    answer([withOrder(responseRow("older"), "a")]);
    await settle();

    // Assert
    expect(acts).toEqual(["compensate", "end"]);
  });

  it("ends the hold when the daemon refuses the page", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => create(GetFeedPageResponseSchema, { result: { case: "error", value: {} } }) });
    const { acts, scroll } = recorded();
    const { controller, host } = fixture(h, {}, { scroll });
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    acts.length = 0;

    // Act
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();

    // Assert
    expect(acts).toEqual(["begin", "end"]);
  });

  it("ends the hold when the walk never reached the daemon", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () => {
        throw new Error("gone");
      },
    });
    const { acts, scroll } = recorded();
    const { controller, host } = fixture(h, {}, { scroll });
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    acts.length = 0;

    // Act
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();

    // Assert
    expect(acts).toEqual(["begin", "end"]);
  });

  it("ends the hold when the landed page cannot be read", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () => create(GetFeedPageResponseSchema, { result: { case: "success", value: page([withoutOrder(responseRow("older"))]) } }),
    });
    const { acts, scroll } = recorded();
    const { controller, host } = fixture(h, {}, { scroll });
    controller.applyPage(page([responseRow("a")], { hasMore: true }), "replace");
    acts.length = 0;

    // Act
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();

    // Assert
    expect(acts).toEqual(["begin", "end"]);
  });
});

describe("createFeedController: a turn's earlier-steps indicator", () => {
  /** A page holding an earlier-steps row under a turn's prompt, older pages remaining. */
  const gapPage = (hasMore = true) =>
    page([rowWith("gap", { case: "earlierSteps", value: {} }), responseRow("b")], { hasMore });

  /** The earlier-steps indicator the page drew. */
  const indicatorOf = (host: HTMLElement): HTMLElement & { disabled: boolean } => {
    const found = host.querySelector<HTMLElement & { disabled: boolean }>("[data-earlier-steps]");
    if (found === null) throw new Error("the feed drew no earlier-steps indicator");
    return found;
  };

  it("asks for the older page when the indicator comes into view", async () => {
    // Arrange
    const { h, answer } = heldPage();
    const { controller, host } = fixture(h);
    controller.applyPage(gapPage(), "replace");

    // Act
    fireIntersection(indicatorOf(host), true);
    await settle();

    // Assert
    expect(h.calls.getFeedPage.map((a) => a.page.case)).toEqual(["olderThan"]);
    answer([withOrder(responseRow("older"), "a")]);
    await settle();
  });

  it("turns the indicator while the page loads", async () => {
    // Arrange
    const { h, answer } = heldPage();
    const { controller, host } = fixture(h);
    controller.applyPage(gapPage(), "replace");

    // Act
    fireIntersection(indicatorOf(host), true);
    await settle();

    // Assert
    expect({ loading: indicatorOf(host).hasAttribute(WALK_LOADING_ATTRIBUTE), text: indicatorOf(host).textContent }).toEqual({
      loading: true,
      text: "",
    });
    answer([withOrder(responseRow("older"), "a")]);
    await settle();
  });

  it("asks one page when the indicator and the top control are sighted together", async () => {
    // Arrange
    const { h, answer } = heldPage();
    const { controller, host } = fixture(h);
    controller.applyPage(gapPage(), "replace");

    // Act
    fireIntersection(indicatorOf(host), true);
    fireIntersection(host.querySelector("[data-load-more]") as Element, true);
    await settle();

    // Assert
    expect(h.calls.getFeedPage).toHaveLength(1);
    answer([withOrder(responseRow("older"), "a")]);
    await settle();
  });

  it("re-asks the observer about the indicator once a page lands, so a turn still short of its steps keeps loading", async () => {
    // Arrange
    const { h, answer } = heldPage();
    const { controller, host } = fixture(h);
    controller.applyPage(gapPage(), "replace");
    const indicator = indicatorOf(host);
    fireIntersection(indicator, true);
    await settle();
    const observe = vi.spyOn(globalThis.IntersectionObserver.prototype, "observe");

    // Act
    answer([withOrder(responseRow("older"), "a")]);
    await settle();

    // Assert
    expect(observe.mock.calls.filter(([el]) => el === indicator)).toHaveLength(1);
    observe.mockRestore();
  });

  it("rests the indicator and draws the refusal beside it when the daemon refuses the page", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => create(GetFeedPageResponseSchema, { result: { case: "error", value: {} } }) });
    const { controller, host } = fixture(h);
    controller.applyPage(gapPage(), "replace");

    // Act
    fireIntersection(indicatorOf(host), true);
    await settle();

    // Assert
    const indicator = indicatorOf(host);
    expect({
      loading: indicator.hasAttribute(WALK_LOADING_ATTRIBUTE),
      disabled: indicator.disabled,
      beside: indicator.nextElementSibling?.getAttribute("data-arm"),
    }).toEqual({ loading: false, disabled: false, beside: "error" });
  });

  it("records the daemon's refusal of the page in the log", async () => {
    // Arrange
    const capture = captureLogRecords();
    const h = harness({ getFeedPage: () => create(GetFeedPageResponseSchema, { result: { case: "error", value: {} } }) });
    const { controller, host } = fixture(h);
    controller.applyPage(gapPage(), "replace");

    // Act
    fireIntersection(indicatorOf(host), true);
    await settle();

    // Assert
    const record = await forwardedRecord(capture, "feed.page-refused");
    expect(record.context).toMatchObject({ feed: "root", arm: "unset" });
  });

  it("rests the indicator and draws a transport refusal beside it, recorded by the unary layer, when the daemon is unreachable", async () => {
    // Arrange
    const capture = captureLogRecords();
    const h = harness({
      getFeedPage: () => {
        throw new Error("gone");
      },
    });
    const { controller, host } = fixture(h);
    controller.applyPage(gapPage(), "replace");

    // Act
    fireIntersection(indicatorOf(host), true);
    await settle();

    // Assert
    const indicator = indicatorOf(host);
    const record = await forwardedRecord(capture, "rpc.unary-transport-failure");
    expect({
      loading: indicator.hasAttribute(WALK_LOADING_ATTRIBUTE),
      beside: indicator.nextElementSibling?.getAttribute("data-arm"),
      rpc: record.context?.rpc,
    }).toEqual({ loading: false, beside: "transport", rpc: "GetFeedPage" });
  });

  it("clears the refusal beside the indicator when the walk is asked again", async () => {
    // Arrange
    let refuse = true;
    const h = harness({
      getFeedPage: () =>
        refuse
          ? create(GetFeedPageResponseSchema, { result: { case: "error", value: {} } })
          : new Promise(() => undefined),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(gapPage(), "replace");
    fireIntersection(indicatorOf(host), true);
    await settle();
    refuse = false;

    // Act
    indicatorOf(host).click();
    await settle();

    // Assert
    expect(host.querySelectorAll(".refusal")).toHaveLength(0);
  });

  it("asks nothing when sighted with the feed at its start", async () => {
    // Arrange
    const h = harness();
    const { controller, host } = fixture(h);
    controller.applyPage(gapPage(false), "replace");

    // Act
    fireIntersection(indicatorOf(host), true);
    await settle();

    // Assert
    expect(h.calls.getFeedPage).toEqual([]);
  });

  it("stops watching the indicator once the daemon removes its row", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(gapPage(), "replace");
    const indicator = indicatorOf(host);

    // Act
    controller.upsert(rowWith("gap", { case: "removed", value: {} }));

    // Assert
    expect(() => fireIntersection(indicator, true)).toThrow(/no IntersectionObserver/);
  });
});

describe("createFeedController: a card's clocks stop when its unit settles", () => {
  /** A fixture drawing REAL tool-call cards on a ticker the test can count. */
  function ticking(): Fixture & { ticker: CountingTicker } {
    const ticker = countingTicker();
    const f = fixture(
      harness({ ticker }),
      {},
      { renderers: { simpleToolCall: drawFeedSimpleToolCall } },
    );
    return { ...f, ticker };
  }

  it("leaves nothing subscribed once the call has returned", () => {
    // Arrange: a running call, holding its quiet-for clock.
    const { controller, ticker } = ticking();
    controller.applyPage(page([toolCallRow("t", "running")]), "replace");
    expect(ticker.live()).toBe(1);
    // Act: the terminal frame for the same row.
    controller.upsert(toolCallRow("t", "returned"));
    // Assert.
    expect(ticker.live()).toBe(0);
  });

  it("does not leak the previous subscription when a running row is re-pushed", () => {
    // Arrange.
    const { controller, ticker } = ticking();
    controller.applyPage(page([toolCallRow("t", "running")]), "replace");
    // Act: three more live frames of the same row.
    for (let i = 0; i < 3; i += 1)
      controller.upsert(toolCallRow("t", "running"));
    // Assert: one card, one clock — not one per push.
    expect(ticker.live()).toBe(1);
  });

  it("stops every remaining clock in a turn when that turn's end lands", () => {
    // Arrange: a call still drawn as running when its turn finishes.
    const { controller, ticker } = ticking();
    controller.applyPage(
      page([toolCallRow("t", "running", { turn: "turn-1" })]),
      "replace",
    );
    expect(ticker.live()).toBe(1);
    // Act.
    controller.upsert(turnEndedRow("e", "turn-1"));
    // Assert.
    expect(ticker.live()).toBe(0);
  });

  it("stops the turn's clocks when an interjection's end lands, though that end draws nothing", () => {
    // Arrange: a running call; the controller draws the terminal row itself,
    // and an interjection's draws nothing but is still the turn's ending row.
    const ticker = countingTicker();
    const { controller } = fixture(
      harness({ ticker }),
      {},
      {
        renderers: { simpleToolCall: drawFeedSimpleToolCall },
      },
    );
    controller.applyPage(
      page([toolCallRow("t", "running", { turn: "turn-1" })]),
      "replace",
    );
    const interjected = turnEndedRow("e", "turn-1", "interrupted");
    if (
      interjected.row.case !== "turnEnded" ||
      interjected.row.value.outcome.case !== "interrupted"
    ) {
      throw new Error("the fixture is not an interrupted ending");
    }
    interjected.row.value.outcome.value.command = {
      case: "interjection",
      value: create(FeedTurnEndedInterruptedInterjectionSchema, {}),
    };
    // Act.
    controller.upsert(interjected);
    // Assert.
    expect(ticker.live()).toBe(0);
  });

  it("freezes the reading the backstop stopped on, rather than blanking it", () => {
    // Arrange.
    vi.setSystemTime(10_000);
    const { controller, host, ticker } = ticking();
    controller.applyPage(
      page([toolCallRow("t", "running", { turn: "turn-1", beatAtMs: 7000n })]),
      "replace",
    );
    // Act.
    controller.upsert(turnEndedRow("e", "turn-1"));
    vi.advanceTimersByTime(60_000);
    // Assert: the last reading stands, and no clock is running behind it.
    expect(host.querySelector(".tool-quiet")?.textContent).toBe("quiet for 3s");
    expect(ticker.live()).toBe(0);
  });

  it("leaves another turn's clocks running, because only the ended turn ended", () => {
    // Arrange: two running calls, in two different turns.
    const { controller, ticker } = ticking();
    controller.applyPage(
      page([
        toolCallRow("t1", "running", { turn: "turn-1" }),
        toolCallRow("t2", "running", { turn: "turn-2" }),
      ]),
      "replace",
    );
    expect(ticker.live()).toBe(2);
    // Act: only turn-1 ends.
    controller.upsert(turnEndedRow("e", "turn-1"));
    // Assert: turn-2's call is still counting.
    expect(ticker.live()).toBe(1);
  });

  it("leaves a row's discard hooks in place when its turn ends, since the row stays on screen", () => {
    // Arrange: a running call whose card also holds a non-clock teardown (a
    // measurer's observer, say), in a turn that is about to end.
    let disposed = 0;
    const ticker = countingTicker();
    const { controller } = fixture(
      harness({ ticker }),
      {},
      {
        renderers: {
          simpleToolCall: (u, rc) => {
            const el = drawFeedSimpleToolCall(u, rc);
            onDiscard(el, () => (disposed += 1));
            return el;
          },
        },
      },
    );
    controller.applyPage(
      page([toolCallRow("t", "running", { turn: "turn-1" })]),
      "replace",
    );

    // Act
    controller.upsert(turnEndedRow("e", "turn-1"));

    // Assert: the clock stopped, and the hook did not run.
    expect(ticker.live()).toBe(0);
    expect(disposed).toBe(0);
  });

  it("leaves a present clock counting when its turn ends, since an age stays true", () => {
    // Arrange: a settled card whose only clock is an "ago" reading.
    const ticker = countingTicker();
    const { controller } = fixture(
      harness({ ticker }),
      {},
      {
        renderers: {
          simpleToolCall: (_u, rc) => {
            const el = document.createElement("span");
            tickWhileShown(el, rc.ctx.ticker, () => {});
            return el;
          },
        },
      },
    );
    controller.applyPage(
      page([toolCallRow("t", "returned", { turn: "turn-1" })]),
      "replace",
    );

    // Act
    controller.upsert(turnEndedRow("e", "turn-1"));

    // Assert: the age is still counting.
    expect(ticker.live()).toBe(1);
  });

  it("leaves a turnless row's clocks running, since no turn ended under it", () => {
    // Arrange.
    const { controller, ticker } = ticking();
    controller.applyPage(
      page([
        toolCallRow("t1", "running"),
        toolCallRow("t2", "running", { turn: "turn-1" }),
      ]),
      "replace",
    );
    // Act.
    controller.upsert(turnEndedRow("e", "turn-1"));
    // Assert: the row that names no turn is untouched.
    expect(ticker.live()).toBe(1);
  });
});

// A FOLD SURVIVES A FULL PAGE REPLACE (owner ruling, 2026-09-18: a redraw never
// un-toggles, whatever its shape). An upsert carries the reader's expansions
// off the element it replaces; a replace has no such element, so the feed
// snapshots them by row id across the teardown.

describe("createFeedController: folds across a page replace", () => {
  /** A fixture whose response rows draw one section of CLASSES apiece. */
  function drawing(className: string): Fixture {
    return fixture(
      harness(),
      {},
      {
        renderers: {
          response: () => {
            const el = document.createElement("div");
            el.className = className;
            return el;
          },
        },
      },
    );
  }

  /** The drawn fold of row ID, or null. */
  function fold(
    host: HTMLElement,
    id: string,
    cls = "tool-fold",
  ): HTMLElement | null {
    return host.querySelector<HTMLElement>(`[data-feed-row="${id}"] .${cls}`);
  }

  it("keeps a fold the reader opened open across the replace", () => {
    // Arrange
    const { controller, host } = drawing("tool-card tool-fold");
    controller.applyPage(page([responseRow("a")]), "replace");
    fold(host, "a")?.classList.add("expanded");
    // Act
    controller.applyPage(page([responseRow("a")]), "replace");
    // Assert
    expect(fold(host, "a")?.classList.contains("expanded")).toBe(true);
  });

  it("leaves a fold the reader never opened closed across the replace", () => {
    // Arrange
    const { controller, host } = drawing("tool-card tool-fold");
    controller.applyPage(page([responseRow("a")]), "replace");
    // Act
    controller.applyPage(page([responseRow("a")]), "replace");
    // Assert
    expect(fold(host, "a")?.classList.contains("expanded")).toBe(false);
  });

  it("retains no key for a row the replacing page dropped", () => {
    // Arrange: the reader opens `a`, and the next page no longer serves it.
    const { controller, host } = drawing("tool-card tool-fold");
    controller.applyPage(page([responseRow("a"), responseRow("b")]), "replace");
    fold(host, "a")?.classList.add("expanded");
    controller.applyPage(page([responseRow("b")]), "replace");
    // Act: `a` comes back later as a row nobody has opened.
    controller.applyPage(page([responseRow("a")]), "replace");
    // Assert
    expect(fold(host, "a")?.classList.contains("expanded")).toBe(false);
  });

  it("keeps an expanded bubble's scroll box open across the replace", () => {
    // Arrange: the 50vh response bubble rides the same carry path.
    const { controller, host } = drawing("bubble bubble-scroll");
    controller.applyPage(page([responseRow("a")]), "replace");
    fold(host, "a", "bubble-scroll")?.classList.add("expanded");
    // Act
    controller.applyPage(page([responseRow("a")]), "replace");
    // Assert
    expect(
      fold(host, "a", "bubble-scroll")?.classList.contains("expanded"),
    ).toBe(true);
  });
});

/**
 * EVERY ROW IS PLACED BY THE DAEMON'S KEY, NEVER BY ARRIVAL (owner ruling,
 * 2026-09-27: a late row lands where it would have been had it not been late).
 * `FeedRow.order` is opaque and compared as a string; these tests state every
 * key they depend on rather than leaning on the fixtures' build order.
 */
describe("createFeedController: every row is placed by its order key", () => {
  /** A page of rows keyed exactly as listed. */
  function keyed(rows: ReadonlyArray<[FeedRow, string]>): FeedRow[] {
    return rows.map(([row, key]) => withOrder(row, key));
  }

  /** The incident's feed: a prompt, a response, the answer and its turn end. */
  function incidentPage(hasMore = false) {
    return page(
      keyed([
        [userPromptRow("prompt", "why", "t1"), "k0100"],
        [responseRow("early", "looking", undefined, "t1"), "k0200"],
        [responseRow("answer", "because", undefined, "t1"), "k0500"],
        [turnEndedRow("end", "t1", "concluded", "answer"), "k0600"],
      ]),
      { hasMore },
    );
  }

  it("draws two late rows at their true place, not below the rows that arrived before them", () => {
    // Arrange — the answer and its turn end are already drawn.
    const { controller, host } = fixture();
    controller.applyPage(incidentPage(), "replace");
    // Act — two response rows whose keys sort between `early` and `answer`
    // arrive AFTER everything else (the 14:36:58 push).
    controller.upsert(
      withOrder(responseRow("late-1", "one", undefined, "t1"), "k0300"),
    );
    controller.upsert(
      withOrder(responseRow("late-2", "two", undefined, "t1"), "k0400"),
    );
    // Assert
    expect(drawnIds(host)).toEqual([
      "prompt",
      "early",
      "late-1",
      "late-2",
      "answer",
      "end",
    ]);
  });

  it("places a page's rows by their keys, not by the page's sequence", () => {
    // Arrange
    const { controller, host } = fixture();
    // Act
    controller.applyPage(
      page(
        keyed([
          [responseRow("b"), "k2"],
          [responseRow("a"), "k1"],
        ]),
      ),
      "replace",
    );
    // Assert
    expect(drawnIds(host)).toEqual(["a", "b"]);
  });

  it("compares keys code unit by code unit, a prefix first", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(
      page(
        keyed([
          [responseRow("ab"), "ab"],
          [responseRow("b"), "b"],
        ]),
      ),
      "replace",
    );
    // Act
    controller.upsert(withOrder(responseRow("a"), "a"));
    // Assert
    expect(drawnIds(host)).toEqual(["a", "ab", "b"]);
  });

  it("appends a row whose key sorts after every held row at the tail", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(incidentPage(), "replace");
    // Act
    controller.upsert(
      withOrder(userPromptRow("next", "and then", "t2"), "k0700"),
    );
    // Assert
    expect(drawnIds(host).at(-1)).toBe("next");
  });

  it("records an inserted row at INFO with its key and position", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { controller } = fixture();
    controller.applyPage(incidentPage(), "replace");
    // Act
    controller.upsert(withOrder(responseRow("late-1"), "k0300"));
    // Assert
    const record = await forwardedRecord(capture, "feed.row-placed");
    expect({ level: record.level.case, context: record.context }).toEqual({
      level: "info",
      context: expect.objectContaining({
        row: "late-1",
        key: "k0300",
        outcome: "inserted",
        position: 2,
      }) as unknown,
    });
  });

  it("records a row appended at the tail at INFO", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { controller } = fixture();
    controller.applyPage(incidentPage(), "replace");
    // Act
    controller.upsert(withOrder(responseRow("next"), "k0700"));
    // Assert
    const record = await forwardedRecord(capture, "feed.row-placed");
    expect({ level: record.level.case, context: record.context }).toEqual({
      level: "info",
      context: expect.objectContaining({
        row: "next",
        key: "k0700",
        outcome: "appended",
        position: 4,
      }) as unknown,
    });
  });

  it("records the frame that painted a replaced page at INFO after two frames", async () => {
    // Arrange
    const queued: FrameRequestCallback[] = [];
    vi.stubGlobal("requestAnimationFrame", (fn: FrameRequestCallback) => queued.push(fn));
    const capture = captureLogRecords();
    const { controller } = fixture();
    controller.applyPage(incidentPage(), "replace");
    // Act
    queued.shift()?.(0);
    queued.shift()?.(0);
    // Assert
    const record = await forwardedRecord(capture, "feed.page-painted");
    vi.unstubAllGlobals();
    expect({ level: record.level.case, context: record.context }).toEqual({
      level: "info",
      context: expect.objectContaining({ rows: 4 }) as unknown,
    });
  });

  it("records no painted frame before the second frame has run", async () => {
    // Arrange
    const queued: FrameRequestCallback[] = [];
    vi.stubGlobal("requestAnimationFrame", (fn: FrameRequestCallback) => queued.push(fn));
    const capture = captureLogRecords();
    const { controller } = fixture();
    // Act
    controller.applyPage(incidentPage(), "replace");
    queued.shift()?.(0);
    // Assert
    const records = await forwardedRecords(capture);
    vi.unstubAllGlobals();
    expect(records.some((r) => r.operation === "feed.page-painted")).toBe(false);
  });

  it("records no painted frame for a prepended page", async () => {
    // Arrange
    const queued: FrameRequestCallback[] = [];
    vi.stubGlobal("requestAnimationFrame", (fn: FrameRequestCallback) => queued.push(fn));
    const capture = captureLogRecords();
    const { controller } = fixture();
    // Act
    controller.applyPage(incidentPage(), "prepend");
    // Assert
    const frames = queued.length;
    vi.unstubAllGlobals();
    expect(frames).toBe(0);
    expect((await forwardedRecords(capture)).some((r) => r.operation === "feed.page-painted")).toBe(false);
  });

  it("records a placed page at INFO with its row count and key span", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { controller } = fixture();
    // Act
    controller.applyPage(incidentPage(), "replace");
    // Assert
    const record = await forwardedRecord(capture, "feed.page-placed");
    expect({ level: record.level.case, context: record.context }).toEqual({
      level: "info",
      context: expect.objectContaining({
        rows: 4,
        first_key: "k0100",
        last_key: "k0600",
      }) as unknown,
    });
  });

  it("does not draw a late row older than the loaded page while older pages remain", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(incidentPage(true), "replace");
    // Act
    controller.upsert(withOrder(responseRow("history"), "k0050"));
    // Assert
    expect(drawnIds(host)).toEqual(["prompt", "early", "answer", "end"]);
  });

  it("records a late row left to the walk at INFO as unloaded history", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { controller } = fixture();
    controller.applyPage(incidentPage(true), "replace");
    // Act
    controller.upsert(withOrder(responseRow("history"), "k0050"));
    // Assert
    const record = await forwardedRecord(capture, "feed.row-placed");
    expect({ level: record.level.case, context: record.context }).toEqual({
      level: "info",
      context: expect.objectContaining({
        row: "history",
        key: "k0050",
        outcome: "unloadedHistory",
      }) as unknown,
    });
  });

  it("draws the late row in its place once the walk brings its page", async () => {
    // Arrange — the older page the daemon serves holds the late row in place.
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, {
          result: {
            case: "success",
            value: page(
              keyed([
                [responseRow("oldest"), "k0010"],
                [responseRow("history"), "k0050"],
              ]),
            ),
          },
        }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(incidentPage(true), "replace");
    controller.upsert(withOrder(responseRow("history"), "k0050"));
    // Act
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    // Assert
    expect(drawnIds(host)).toEqual([
      "oldest",
      "history",
      "prompt",
      "early",
      "answer",
      "end",
    ]);
  });

  it("inserts a late row older than every held row at the top when the feed is at its start", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(incidentPage(false), "replace");
    // Act
    controller.upsert(withOrder(responseRow("first"), "k0050"));
    // Assert
    expect(drawnIds(host)[0]).toBe("first");
  });

  it("draws the rows pushed into a feed opened empty while older pages remain", () => {
    // Arrange — an opening with no history source yet: no rows, has_more.
    const { controller, host } = fixture();
    controller.applyPage(page([], { hasMore: true }), "replace");
    // Act — the daemon pushes the loaded history, oldest first.
    controller.upsert(withOrder(userPromptRow("prompt", "why", "t1"), "k0100"));
    controller.upsert(withOrder(responseRow("answer", "because", undefined, "t1"), "k0500"));
    // Assert
    expect(drawnIds(host)).toEqual(["prompt", "answer"]);
  });

  it("never moves a held row when it is re-pushed", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(incidentPage(), "replace");
    // Act — the early response grows.
    controller.upsert(
      withOrder(
        responseRow("early", "looking harder", undefined, "t1"),
        "k0200",
      ),
    );
    // Assert
    expect(drawnIds(host)).toEqual(["prompt", "early", "answer", "end"]);
  });

  it("keeps a held row where it was when a re-push changes its key", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(incidentPage(), "replace");
    // Act — the daemon breaks the fixed-key invariant.
    controller.upsert(
      withOrder(responseRow("early", "moved?", undefined, "t1"), "k0900"),
    );
    // Assert
    expect(drawnIds(host)).toEqual(["prompt", "early", "answer", "end"]);
  });

  it("records a re-push that changed a held row's key at ERROR, naming both keys", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { controller } = fixture();
    controller.applyPage(incidentPage(), "replace");
    // Act
    controller.upsert(
      withOrder(responseRow("early", "moved?", undefined, "t1"), "k0900"),
    );
    // Assert
    const record = await forwardedRecord(capture, "feed.row-order-changed");
    expect({ level: record.level.case, context: record.context }).toEqual({
      level: "error",
      context: expect.objectContaining({
        row: "early",
        placed_key: "k0200",
        pushed_key: "k0900",
      }) as unknown,
    });
  });

  it("records a removal carrying another key than its row's at ERROR", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { controller } = fixture();
    controller.applyPage(incidentPage(), "replace");
    // Act
    controller.upsert(withOrder(removedRow("early"), "k0900"));
    // Assert
    const record = await forwardedRecord(capture, "feed.row-order-changed");
    expect(record.level.case).toBe("error");
  });

  it("draws a pinned row below a row pushed after it", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(incidentPage(), "replace");
    controller.upsert(withPinnedOrder(responseRow("bubble"), "~0001"));
    // Act
    controller.upsert(withOrder(responseRow("late"), "k0900"));
    // Assert
    expect(drawnIds(host)).toEqual([
      "prompt",
      "early",
      "answer",
      "end",
      "late",
      "bubble",
    ]);
  });

  it("moves a settling pinned row to its settled key", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(incidentPage(), "replace");
    controller.upsert(withPinnedOrder(responseRow("bubble"), "~0001"));
    controller.upsert(withOrder(responseRow("late"), "k0900"));
    controller.upsert(withOrder(responseRow("bubble", "landed"), "k0950"));
    // Act — a row placed after the settle.
    controller.upsert(withOrder(responseRow("next"), "k0990"));
    // Assert
    expect(drawnIds(host)).toEqual([
      "prompt",
      "early",
      "answer",
      "end",
      "late",
      "bubble",
      "next",
    ]);
  });

  it("records a settling pinned row at INFO, naming both keys", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { controller } = fixture();
    controller.applyPage(incidentPage(), "replace");
    controller.upsert(withPinnedOrder(responseRow("bubble"), "~0001"));
    // Act
    controller.upsert(withOrder(responseRow("bubble", "landed"), "k0950"));
    // Assert
    const record = await forwardedRecord(capture, "feed.row-settled");
    expect({ level: record.level.case, context: record.context }).toEqual({
      level: "info",
      context: expect.objectContaining({
        row: "bubble",
        pinned_key: "~0001",
        key: "k0950",
      }) as unknown,
    });
  });

  it("settles a pinned row a page serves at its settled key", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(incidentPage(), "replace");
    controller.upsert(withPinnedOrder(responseRow("bubble"), "~0001"));
    controller.upsert(withOrder(responseRow("late"), "k0900"));
    // Act — a reconnect's page carries the bubble already settled.
    controller.applyPage(
      page(
        keyed([
          [responseRow("bubble", "landed"), "k0450"],
          [responseRow("late"), "k0900"],
        ]),
      ),
      "prepend",
    );
    // Assert
    expect(drawnIds(host)).toEqual([
      "prompt",
      "early",
      "bubble",
      "answer",
      "end",
      "late",
    ]);
  });

  it("keeps a pinned row in place when it is re-pushed pinned at another key", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(incidentPage(), "replace");
    controller.upsert(withPinnedOrder(responseRow("bubble"), "~0001"));
    // Act — the daemon breaks the fixed-key invariant for a still-pinned row.
    controller.upsert(withPinnedOrder(responseRow("bubble"), "k0150"));
    // Assert
    expect(drawnIds(host)).toEqual([
      "prompt",
      "early",
      "answer",
      "end",
      "bubble",
    ]);
  });

  it("records a new row carrying another row's key at ERROR", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { controller } = fixture();
    controller.applyPage(incidentPage(), "replace");
    // Act
    controller.upsert(withOrder(responseRow("twin"), "k0200"));
    // Assert
    const record = await forwardedRecord(capture, "feed.row-order-duplicate");
    expect({ level: record.level.case, context: record.context }).toEqual({
      level: "error",
      context: expect.objectContaining({
        row: "twin",
        key: "k0200",
        holder: "early",
      }) as unknown,
    });
  });

  it.each([
    [
      "a pushed row with no order",
      () => withoutOrder(responseRow("x")),
      "FeedRow.order",
    ],
    [
      "a pushed row with an empty key",
      () => withOrder(responseRow("x"), ""),
      "FeedRow.order.key",
    ],
    [
      "a removal with no order",
      () => withoutOrder(removedRow("x")),
      "FeedRow.order",
    ],
  ])("refuses %s as a malformed view", (_name, build, path) => {
    // Arrange
    const { controller } = fixture();
    let refused: unknown = null;
    // Act
    try {
      controller.upsert(build());
    } catch (err) {
      refused = err;
    }
    // Assert
    expect(refused instanceof MalformedView ? refused.path : refused).toBe(
      path,
    );
  });

  it("refuses a page holding a row with no order and keeps the rows already drawn", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(incidentPage(), "replace");
    let refused: unknown = null;
    // Act
    try {
      controller.applyPage(
        page([responseRow("a"), withoutOrder(responseRow("b"))]),
        "replace",
      );
    } catch (err) {
      refused = err;
    }
    // Assert
    expect({
      refused: refused instanceof MalformedView,
      drawn: drawnIds(host),
    }).toEqual({
      refused: true,
      drawn: ["prompt", "early", "answer", "end"],
    });
  });

  it("files an older page holding a row with no order as frame_undecodable", async () => {
    // Arrange
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, {
          result: {
            case: "success",
            value: page([withoutOrder(responseRow("older"))]),
          },
        }),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(incidentPage(true), "replace");
    // Act
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();
    // Assert
    expect(h.sink.reported).toEqual(["frameUndecodable"]);
  });
});

describe("createFeedController: selected and expanded are one state", () => {
  /** A capped bubble, as drawBubble lays one out: the box under the bubble. */
  function cappedBubble(): HTMLElement {
    const el = document.createElement("div");
    el.className = "bubble";
    const box = document.createElement("div");
    box.className = "bubble-scroll";
    el.append(box);
    return el;
  }

  /** A controller on FEED drawing capped bubbles, its expand hook recorded. */
  function governing(feed: "root" | FeedId = "root") {
    const h = harness();
    const host = document.createElement("div");
    document.body.replaceChildren(host);
    const expands: Array<[string, boolean]> = [];
    const controller = createFeedController({
      ctx: h.ctx,
      host,
      feed,
      renderers: stubRenderers({ response: cappedBubble }),
      body: defaultBubbleBody,
      revealRow: async () => false,
      bubble: (row) => stubBubble(row),
      bodyContext: {
        ctx: h.ctx,
        arrival: "page",
        feed,
        row: create(FeedRowSchema, {}),
        revealRow: async () => false,
      },
      onSelectionExpand: (section, expanded) => {
        expands.push([
          section.closest("[data-feed-row]")?.getAttribute("data-feed-row") ??
            "",
          expanded,
        ]);
      },
    });
    return { controller, host, expands };
  }

  /** A response row the daemon published selectable. */
  const selectableRow = (id: string): FeedRow => selectable(responseRow(id));

  /** The box of row ID in HOST. */
  function boxOf(host: HTMLElement, id: string): HTMLElement {
    const box = host.querySelector<HTMLElement>(
      `[data-feed-row="${id}"] .bubble > .bubble-scroll`,
    );
    if (box === null) throw new Error(`row ${id} drew no bubble box`);
    return box;
  }

  /** The daemon's selection of ID as a non-final bubble, or none. */
  const bubbleSelection = (id?: string) =>
    selectionOf(id === undefined ? { none: "returnToTail" } : { bubble: id });

  it("stamps a root response row governed and, once the daemon says so, selectable", () => {
    // Arrange
    const { controller, host } = governing();
    // Act
    controller.upsert(selectableRow("r1"));
    // Assert
    const el = host.querySelector('[data-feed-row="r1"]');
    expect([
      el?.hasAttribute("data-selection-governed"),
      el?.hasAttribute("data-selectable"),
    ]).toEqual([true, true]);
  });

  it("stamps nothing on a sub-feed's rows", () => {
    // Arrange
    const { controller, host } = governing(feedId("sub"));
    // Act
    controller.upsert(selectableRow("r1"));
    // Assert
    expect(
      host
        .querySelector('[data-feed-row="r1"]')
        ?.hasAttribute("data-selection-governed"),
    ).toBe(false);
  });

  it("marks a bubble-arm selection with the selection mark", () => {
    // Arrange
    const { controller, host } = governing();
    controller.upsert(selectableRow("r1"));
    // Act
    controller.applySelection(bubbleSelection("r1"));
    // Assert
    expect(
      host
        .querySelector('[data-feed-row="r1"]')
        ?.getAttribute(SELECTED_ROW_ATTRIBUTE),
    ).toBe("bubble");
  });

  it("expands the selected bubble", () => {
    // Arrange
    const { controller, host } = governing();
    controller.upsert(selectableRow("r1"));
    // Act
    controller.applySelection(bubbleSelection("r1"));
    // Assert
    expect(boxOf(host, "r1").classList.contains(EXPANDED_CLASS)).toBe(true);
  });

  it("collapses the bubble a new selection moved off", () => {
    // Arrange
    const { controller, host } = governing();
    controller.upsert(selectableRow("r1"));
    controller.upsert(selectableRow("r2"));
    controller.applySelection(bubbleSelection("r1"));
    // Act
    controller.applySelection(bubbleSelection("r2"));
    // Assert
    expect(
      [boxOf(host, "r1"), boxOf(host, "r2")].map((b) =>
        b.classList.contains(EXPANDED_CLASS),
      ),
    ).toEqual([false, true]);
  });

  it("collapses the selected bubble when the selection ends", () => {
    // Arrange
    const { controller, host } = governing();
    controller.upsert(selectableRow("r1"));
    controller.applySelection(bubbleSelection("r1"));
    // Act
    controller.applySelection(bubbleSelection());
    // Assert
    expect(boxOf(host, "r1").classList.contains(EXPANDED_CLASS)).toBe(false);
  });

  it("runs the host's expand hook for every box it opens or closes, and no other", () => {
    // Arrange
    const { controller, expands } = governing();
    controller.upsert(selectableRow("r1"));
    controller.upsert(selectableRow("r2"));
    // Act
    controller.applySelection(bubbleSelection("r1"));
    controller.applySelection(bubbleSelection("r2"));
    // Assert
    expect(expands).toEqual([
      ["r1", true],
      ["r1", false],
      ["r2", true],
    ]);
  });

  it("reports a bubble arm with no row as malformed", () => {
    // Arrange
    const { controller } = governing();
    // Act / Assert
    expect(() =>
      controller.applySelection(
        create(FeedSelectionSchema, {
          selection: { case: "bubble", value: {} },
        }),
      ),
    ).toThrow(MalformedView);
  });
});

// A PAGE THE HOST STOPS SHOWING FREES EVERY ROW OLDER THAN ITS NEWEST DAEMON
// PAGE (owner ruling, 2026-10-15); every row at or after that page's oldest
// row stays, pushed ones included.
describe("createFeedController: freeing rows older than the newest daemon page", () => {
  /** A feed holding rows k1..k4, oldest first, at its start. */
  function heldFeed(h: ReturnType<typeof harness>) {
    const f = fixture(h);
    f.controller.applyPage(
      page(["k1", "k2", "k3", "k4"].map((key) => withOrder(responseRow(key), key))),
      "replace",
    );
    return f;
  }

  it("frees every row sorting before the newest page's oldest row", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => newestPageAnswer([withOrder(responseRow("k3"), "k3")]) });
    const { controller, host } = heldFeed(h);

    // Act
    await controller.freeOlderThanNewestPage();

    // Assert
    expect(drawnIds(host)).toEqual(["k3", "k4"]);
  });

  it("asks the daemon for its newest page to learn where that page starts", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => newestPageAnswer([withOrder(responseRow("k3"), "k3")]) });
    const { controller } = heldFeed(h);

    // Act
    await controller.freeOlderThanNewestPage();

    // Assert
    expect(h.calls.getFeedPage.map((ask) => ask.page.case)).toEqual(["first"]);
  });

  it("keeps a row pushed while the ask was in flight", async () => {
    // Arrange: the push lands before the daemon's answer does.
    let pushLate: () => void = () => undefined;
    const h = harness({
      getFeedPage: () => {
        pushLate();
        return newestPageAnswer([withOrder(responseRow("k3"), "k3")]);
      },
    });
    const { controller, host } = heldFeed(h);
    pushLate = () => controller.upsert(withOrder(responseRow("k5"), "k5"));

    // Act
    await controller.freeOlderThanNewestPage();

    // Assert
    expect(drawnIds(host)).toEqual(["k3", "k4", "k5"]);
  });

  it("offers older pages again once it freed rows", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => newestPageAnswer([withOrder(responseRow("k3"), "k3")]) });
    const { controller, host } = heldFeed(h);

    // Act
    await controller.freeOlderThanNewestPage();

    // Assert
    expect([controller.hasMoreHistory(), host.querySelector("[data-load-more]") !== null]).toEqual([true, true]);
  });

  it("asks for the next older page above the oldest row it kept", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => newestPageAnswer([withOrder(responseRow("k3"), "k3")]) });
    const { controller, host } = heldFeed(h);
    await controller.freeOlderThanNewestPage();

    // Act
    host.querySelector<HTMLElement>("[data-load-more]")?.click();
    await settle();

    // Assert
    const ask = h.calls.getFeedPage[1]?.page;
    expect(ask?.case === "olderThan" ? ask.value.oldestHeld?.key : undefined).toBe("k3");
  });

  it("frees nothing when the newest page holds no row", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => newestPageAnswer([]) });
    const { controller, host } = heldFeed(h);

    // Act
    await controller.freeOlderThanNewestPage();

    // Assert
    expect(drawnIds(host)).toEqual(["k1", "k2", "k3", "k4"]);
  });

  it("frees nothing, draws no refusal and logs why when the daemon cannot be reached", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const h = harness({
      getFeedPage: () => {
        throw new Error("gone");
      },
    });
    const { controller, host } = heldFeed(h);

    // Act
    await controller.freeOlderThanNewestPage();

    // Assert
    const record = await forwardedRecord(capture, "feed.unshown-trim-refused");
    expect([drawnIds(host).length, host.querySelector(".refusal"), record.level.case, record.context?.arm]).toEqual([
      4,
      null,
      "warn",
      "transport",
    ]);
  });

  it("frees nothing and logs why when the daemon refuses the ask", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const h = harness({ getFeedPage: () => create(GetFeedPageResponseSchema, { result: { case: "error", value: {} } }) });
    const { controller, host } = heldFeed(h);

    // Act
    await controller.freeOlderThanNewestPage();

    // Assert
    const record = await forwardedRecord(capture, "feed.unshown-trim-refused");
    expect([drawnIds(host).length, record.context?.arm]).toEqual([4, "error"]);
  });

  it("asks for the newest page only once the page's in-place adoption settles", async () => {
    // Arrange
    const h = harness({ getFeedPage: () => newestPageAnswer([withOrder(responseRow("k3"), "k3")]) });
    const { controller, host } = heldFeed(h);
    h.ctx.holdForAdoption();
    const trim = controller.freeOlderThanNewestPage();
    await settle();
    const askedWhileHeld = h.calls.getFeedPage.length;

    // Act
    h.ctx.adoptionSettled();
    await trim;

    // Assert
    expect([askedWhileHeld, h.calls.getFeedPage.length, drawnIds(host)]).toEqual([0, 1, ["k3", "k4"]]);
  });

  it("frees nothing, draws no refusal and records the deferral at info when the ask is refused as planned", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const h = harness({ getFeedPage: () => newestPageAnswer([withOrder(responseRow("k3"), "k3")]) });
    const { controller, host } = heldFeed(h);
    h.ctx.quiesce();

    // Act
    await controller.freeOlderThanNewestPage();

    // Assert
    const record = await forwardedRecord(capture, "feed.unshown-trim-deferred");
    expect([drawnIds(host).length, host.querySelector(".refusal"), record.level.case, record.context?.arm]).toEqual([
      4,
      null,
      "info",
      "planned",
    ]);
  });

  it("frees nothing and logs why when the newest page is a page error", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const h = harness({
      getFeedPage: () =>
        create(GetFeedPageResponseSchema, {
          result: {
            case: "success",
            value: create(FeedPageSchema, {
              result: {
                case: "error",
                value: {
                  headline: { text: "a gap", tone: "tone-red" },
                  kind: { case: "historyReplayTruncated", value: { reason: "r" } },
                },
              },
            }),
          },
        }),
    });
    const { controller, host } = heldFeed(h);

    // Act
    await controller.freeOlderThanNewestPage();

    // Assert
    const record = await forwardedRecord(capture, "feed.unshown-trim-page-error");
    expect([drawnIds(host).length, record.level.case, record.context?.headline]).toEqual([4, "warn", "a gap"]);
  });

  it("records how many rows it freed and kept", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const h = harness({ getFeedPage: () => newestPageAnswer([withOrder(responseRow("k3"), "k3")]) });
    const { controller } = heldFeed(h);

    // Act
    await controller.freeOlderThanNewestPage();

    // Assert
    const record = await forwardedRecord(capture, "feed.unshown-trim");
    expect(record.context).toMatchObject({ cut: "k3", dropped: 2, kept: 2 });
  });

  it("runs after an older page already asked for", async () => {
    // Arrange: the older page is asked first, then the trim.
    const h = harness({
      getFeedPage: (request) =>
        request.page.case === "olderThan"
          ? create(GetFeedPageResponseSchema, {
              result: { case: "success", value: page([withOrder(responseRow("k0"), "k0")], { hasMore: true }) },
            })
          : newestPageAnswer([withOrder(responseRow("k3"), "k3")]),
    });
    const { controller, host } = fixture(h);
    controller.applyPage(
      page(["k1", "k2", "k3", "k4"].map((key) => withOrder(responseRow(key), key)), { hasMore: true }),
      "replace",
    );
    host.querySelector<HTMLElement>("[data-load-more]")?.click();

    // Act
    await controller.freeOlderThanNewestPage();

    // Assert: the older page landed first, so the trim freed it too.
    expect([h.calls.getFeedPage.map((ask) => ask.page.case), drawnIds(host)]).toEqual([
      ["olderThan", "first"],
      ["k3", "k4"],
    ]);
  });
});

describe("createFeedController: every row's hover stamp", () => {
  /** ROW carrying a hover stamp labelled LABEL, settled at AT_MS. */
  function hovering(row: FeedRow, label: string, atMs = 5_000n): FeedRow {
    row.hover = create(FeedHoverStampSchema, { label: { text: label }, atMs });
    return row;
  }

  /** The row element of row ID in HOST. */
  function rowEl(host: HTMLElement, id: string): HTMLElement {
    const el = host.querySelector<HTMLElement>(`[data-feed-row="${id}"]`);
    if (el === null) throw new Error(`no row ${id} is drawn`);
    return el;
  }

  it.each([
    ["an ordinary row", () => responseRow("r")],
    ["a bubble row", () => mergeRow("r")],
  ])("records the stamp of %s on its element as it is drawn", (_name, row) => {
    // Arrange
    const { controller, host } = fixture();
    // Act
    controller.applyPage(page([hovering(row(), "Merge")]), "replace");
    // Assert
    expect(hoverStampOf(rowEl(host, "r"))?.label).toBe("Merge");
  });

  it("restates the stamp when the row is re-pushed with another", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(page([hovering(responseRow("r"), "Response")]), "replace");
    // Act
    controller.upsert(hovering(responseRow("r"), "Response", 9_000n));
    // Assert
    expect(hoverStampOf(rowEl(host, "r"))?.atMs).toBe(9_000);
  });

  it("forgets the stamp when the row is re-pushed with none", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(page([hovering(responseRow("r"), "Response")]), "replace");
    // Act
    controller.upsert(responseRow("r"));
    // Assert
    expect(hoverStampOf(rowEl(host, "r"))).toBeNull();
  });

  it("keeps the card when a re-push changes only the stamp", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(page([hovering(responseRow("r"), "Response")]), "replace");
    const before = host.querySelector(".stub-response");
    // Act
    controller.upsert(hovering(responseRow("r"), "Response", 9_000n));
    // Assert
    expect(host.querySelector(".stub-response")).toBe(before);
  });

  it("keeps a prompt's bubble when a re-push changes its stamp and its flags", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("p1", "one", "t1", true)]), "replace");
    const before = host.querySelector('[data-feed-row="p1"] .bubble');
    // Act
    controller.upsert(hovering(userPromptRow("p1", "one", "t1", false), "Prompt"));
    // Assert
    expect([host.querySelector('[data-feed-row="p1"] .bubble') === before, hoverStampOf(rowEl(host, "p1"))?.label]).toEqual([
      true,
      "Prompt",
    ]);
  });

  it("logs a stamp it adopted in place, naming the feed and the row", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { controller } = fixture();
    controller.applyPage(page([hovering(responseRow("r"), "Response")]), "replace");
    // Act
    controller.upsert(hovering(responseRow("r"), "Response", 9_000n));
    // Assert
    const record = await forwardedRecord(capture, "feed.hover-adopted");
    expect(record.context).toMatchObject({ feed: "root", row: "r" });
  });

  it("redraws a re-push that changes the card, even with the same stamp", () => {
    // Arrange
    const { controller, host } = fixture();
    controller.applyPage(page([hovering(responseRow("r", "one"), "Response")]), "replace");
    const before = host.querySelector(".stub-response");
    // Act
    controller.upsert(hovering(responseRow("r", "two"), "Response"));
    // Assert
    expect(host.querySelector(".stub-response")).not.toBe(before);
  });

  describe("a malformed stamp", () => {
    /** A response row whose stamp settled before it began. */
    function malformed(): FeedRow {
      const row = responseRow("r");
      row.hover = create(FeedHoverStampSchema, { label: { text: "Response" }, atMs: 5_000n, startedAtMs: 6_000n });
      return row;
    }

    it("is refused: the row keeps no stamp", () => {
      // Arrange
      const { controller, host } = fixture();
      // Act
      controller.applyPage(page([malformed()]), "replace");
      // Assert
      expect(hoverStampOf(rowEl(host, "r"))).toBeNull();
    });

    it("still draws the row's card", () => {
      // Arrange
      const { controller, host } = fixture();
      // Act
      controller.applyPage(page([malformed()]), "replace");
      // Assert
      expect(host.querySelector(".stub-response")).not.toBeNull();
    });

    it("is reported once, as frame_undecodable", () => {
      // Arrange
      const { controller, h } = fixture();
      // Act
      controller.applyPage(page([malformed()]), "replace");
      // Assert
      expect(h.sink.reported).toEqual(["frameUndecodable"]);
    });

    it("is recorded at error, naming the row and the field", async () => {
      // Arrange
      const capture = captureLogRecords();
      const { controller } = fixture();
      // Act
      controller.applyPage(page([malformed()]), "replace");
      // Assert
      const record = await forwardedRecord(capture, "feed.row-malformed");
      expect([record.level.case, record.context?.row, record.context?.path]).toEqual(["error", "r", "FeedRow.hover.started_at_ms"]);
    });
  });
});

describe("createFeedController: the empty-feed prompt", () => {
  const prompt = (host: HTMLElement): HTMLElement | null =>
    host.querySelector(".feed-empty-prompt");

  it("is absent before any page arrived", () => {
    const { host } = fixture();
    expect(prompt(host)).toBeNull();
  });

  it("reads Send a prompt once an empty first page arrived", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([]), "replace");
    expect(prompt(host)?.textContent).toBe("Send a prompt");
  });

  describe("as the real stylesheet paints it", () => {
    const cascaded = (property: string): string => {
      const { controller, host } = fixture();
      controller.applyPage(page([]), "replace");
      const drawn = prompt(host);
      if (drawn === null) throw new Error("the empty feed drew no prompt");
      return inDocument(drawn, (el) => cascadedValue(el, property));
    };

    it("is drawn in a sans serif face", () => {
      expect(cascaded("font-family")).toBe("ui-sans-serif, system-ui, sans-serif");
    });

    it("is drawn at one and a half times a bubble's size", () => {
      expect(cascaded("font-size")).toBe("calc(var(--bubble-font-rem) * 1.5rem * var(--feed-text-scale))");
    });
  });

  it("is detached once a row arrives", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([]), "replace");
    controller.upsert(userPromptRow("a", "1"));
    expect(prompt(host)).toBeNull();
  });

  it("is absent from a page that has rows", () => {
    const { controller, host } = fixture();
    controller.applyPage(page([userPromptRow("a", "1")]), "replace");
    expect(prompt(host)).toBeNull();
  });

  it("is never drawn in a sub-feed", () => {
    const { controller, host } = fixture(harness(), {}, {
      feed: { kind: "bubble", value: "x" } as unknown as FeedId,
    });
    controller.applyPage(page([]), "replace");
    expect(prompt(host)).toBeNull();
  });
});
