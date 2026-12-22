// @vitest-environment jsdom
/**
 * body — the one bubble body: the custom element that knows when it joins the
 * document, the cap measurement a metaprompt tree wraps to, and its refusals.
 */
import { columnMeasure, visibleWidth } from "../../src/metaprompt-tree.js";
import { afterEach, describe, expect, it, vi } from "vitest";
import {
  BODY_INVARIANT,
  BUBBLE_BODY_TAG,
  MARKDOWN_SLOT_ATTRIBUTE,
  addSlotMark,
  isMarkdownSlot,
  measureSlotPiecesMarked,
  repaintSlot,
  offerShellRuns,
  requireMarkdownSlot,
  TREE_WIDTH_UNMEASURABLE,
  createBubbleBody,
  firstLineBudgetPx,
  isBubbleBody,
  reserveSlotFirstLine,
  markdownSlot,
  measureTreeWidth,
  treeMeasure,
  TREE_MEASURE_CLASS,
  scaledPx,
  type PieceWidths,
  observeContainingBlock,
  paintBody,
  paintGeneration,
  proseCharacters,
  proseHtml,
  proseSource,
  unparsedProse,
  proseNeedsWidth,
  revealSlot,
  slotText,
  whenSlotPainted,
  type BubbleBody,
} from "../../src/bubble/body.js";
import { drawBubble } from "../../src/bubble/draw.js";
import { RESPONSE_RUN_CLASS } from "../../src/feed/response-run.js";
import { EXPANDED_CLASS } from "../../src/expand.js";
import { FITTING_TREE, WIDE_TREE, stagedCols, treeLineWidths, useTreeLayout } from "../tree-layout.js";
import {
  FEED_TEXT_SCALE_PROPERTY,
  applyFeedTextScale,
  pageFeedTextScale,
  type LiveScale,
} from "../../src/feed/feed-text-scale.js";
import { fireIntersection } from "../intersection-observer.js";
import { tearDownPage } from "../../src/page-teardown.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";
import { fireResize } from "../resize-observer.js";
import { plainProse, promptProse, servedProse, treeProse } from "../prose.js";
import { create } from "@bufbuild/protobuf";
import { ParsedProseSchema, ProseTreeSchema, type ParsedProse } from "../../../proto/gen/ts/frontend/v1/prose_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import { CODE_RUN_CLASS } from "../../src/run-control.js";

afterEach(() => {
  vi.unstubAllGlobals();
  document.body.replaceChildren();
});

/** Place a drawn bubble in the document under its own containing block. */
function mount(el: HTMLElement): HTMLElement {
  const column = document.createElement("div");
  column.append(el);
  document.body.append(column);
  return column;
}

/**
 * A body inside a scroll box inside a bubble (of BUBBLECLASS), attached under
 * its own column unless DETACHED.
 */
function stageBody(opts: { detached?: boolean; bubbleClass?: string; boxClass?: string } = {}): HTMLElement {
  const bubble = document.createElement("div");
  bubble.className = opts.bubbleClass ?? "bubble assistant md";
  const scroll = document.createElement("div");
  scroll.className = opts.boxClass ?? "bubble-scroll bubble-box";
  const body = document.createElement("div");
  body.className = "bubble-body";
  scroll.append(body);
  bubble.append(scroll);
  if (opts.detached !== true) mount(bubble);
  return body;
}

/**
 * A body inside a bubble COALESCED INTO A RESPONSE RUN: column > run > member
 * item > bubble > scroll box > body, the shape feed/response-run.ts builds.
 */
function stageRunMemberBody(): HTMLElement {
  const run = document.createElement("div");
  run.className = RESPONSE_RUN_CLASS;
  const item = document.createElement("div");
  item.className = "feed-item";
  run.append(item);
  const body = stageBody({ detached: true });
  const bubble = body.closest<HTMLElement>(".bubble");
  if (bubble === null) throw new Error("no bubble");
  item.append(bubble);
  mount(run);
  return body;
}

/** The tree the metaprompt renderer recognizes, with its header. */
const TREE = ["Response (✏️ changes made)", "", "1 🔧 Fixed it", "├── 1.1 Detail", "└── 1.2 More"].join(
  "\n",
);

/**
 * `measureTreeWidth` reports the px a tree wraps to: the body's content
 * width at the bubble's CAP, in whole px — and nothing else.
 * `installTreeLayout` stages the reads the way a real engine answers them, so a
 * DETACHED element reads as no box and no style, exactly as in the webview.
 */
describe("the width a tree wraps to is measured against the bubble cap", () => {
  const staged = useTreeLayout();


  it("measures the cap less the chrome, in whole px", () => {
    // Arrange — 77% of 1000px = 770px, less 2 x 10px body padding and the 8px
    // scrollbar gutter = 742px.
    const body = stageBody();
    // Act
    const px = measureTreeWidth(body);
    // Assert
    expect(px).toBe(742);
  });

  it("floors a fractional content width to a whole px", () => {
    // Arrange — 77% of 1001px = 770.77px, less the same 28px of chrome.
    staged.layout.containingPx = 1001;
    const body = stageBody();
    // Act + Assert
    expect(measureTreeWidth(body)).toBe(742);
  });

  it.each([
    ["an overlay bar's 0px", 0, 750],
    ["a classic bar's 14px", 14, 736],
  ] as const)("takes %s measured gutter off the budget", (_label, gutterPx, want) => {
    // Arrange — 770px cap less 20px body padding less the gutter.
    staged.layout.scrollbarPx = gutterPx;
    const body = stageBody();
    // Act
    const px = measureTreeWidth(body);
    // Assert
    expect(px).toBe(want);
  });

  it("takes no gutter off an uncapped bubble's budget, whose box reserves none", () => {
    // Arrange — the uncapped box wears `.bubble-box` alone (BUBBLE_UNCAPPED).
    const body = stageBody({ boxClass: "bubble-box" });
    // Act
    const px = measureTreeWidth(body);
    // Assert — the 8px classic gutter is not taken.
    expect(px).toBe(750);
  });

  it("wraps a collapsed bubble to the same budget as the expanded one", () => {
    // Arrange
    const body = stageBody();
    const scroll = body.parentElement;
    if (scroll === null) throw new Error("no scroll box");
    const collapsed = measureTreeWidth(body);
    // Act
    scroll.classList.add(EXPANDED_CLASS);
    const expanded = measureTreeWidth(body);
    // Assert
    expect(expanded).toBe(collapsed);
  });

  it("resolves the percentage cap against the containing block, so a wider column yields more room", () => {
    // Arrange
    const body = stageBody();
    const narrow = measureTreeWidth(body);
    // Act
    staged.layout.containingPx = 1400;
    const wide = measureTreeWidth(body);
    // Assert
    expect(wide).toBeGreaterThan(narrow);
  });

  it("honors a px max-width cap directly", () => {
    // Arrange — an engine that resolves the cap to px hands it back as px.
    staged.layout.maxWidth = "560px";
    const body = stageBody();
    // Act + Assert — 560 - 20 - 8 = 532px.
    expect(measureTreeWidth(body)).toBe(532);
  });

  it("resolves a single-percentage calc() cap as that percentage", () => {
    // Arrange
    staged.layout.maxWidth = "calc(77%)";
    const body = stageBody();
    // Act + Assert
    expect(measureTreeWidth(body)).toBe(742);
  });

  it("never reads the bubble's own fit-content width", () => {
    // Arrange — the bubble renders far narrower than its cap.
    const body = stageBody();
    const bubble = body.closest<HTMLElement>(".bubble");
    if (bubble === null) throw new Error("no bubble");
    const atCap = measureTreeWidth(body);
    // Act — shrink the bubble's box and the body's own width.
    bubble.style.width = "120px";
    bubble.getBoundingClientRect = () => ({ width: 120 }) as DOMRect;
    Object.defineProperty(body, "clientWidth", { value: 100, configurable: true });
    // Assert — the budget is the cap's, unmoved.
    expect(measureTreeWidth(body)).toBe(atCap);
  });

  it("measures a bubble coalesced into a run against the run's cap", () => {
    // Arrange — the member's own max-width is `none`; the run carries 77%.
    const body = stageRunMemberBody();
    // Act
    const px = measureTreeWidth(body);
    // Assert — the same 742px as a bubble capped by itself.
    expect(px).toBe(742);
  });

  it("resolves a run member's cap against the run's containing block", () => {
    // Arrange
    const body = stageRunMemberBody();
    const narrow = measureTreeWidth(body);
    // Act
    staged.layout.containingPx = 1400;
    const wide = measureTreeWidth(body);
    // Assert
    expect(wide).toBeGreaterThan(narrow);
  });

  it("records the measured budget at debug", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const body = stageBody();
    // Act
    measureTreeWidth(body);
    // Assert
    const record = await forwardedRecord(capture, "bubble.body.tree-width");
    expect(record.context).toMatchObject({ width_px: 742, gutter_px: 8 });
  });
});

/**
 * `treeMeasure` reads every piece a tree wraps by off a hidden probe, each in
 * the element it draws in, in one layout.
 */
describe("the measure a tree wraps by", () => {
  const staged = useTreeLayout();

  it("answers its budget in px", () => {
    // Arrange
    const body = stageBody();
    // Act
    const measure = treeMeasure(body, 742);
    // Assert
    expect([measure.unit, measure.budget]).toEqual(["px", 742]);
  });

  it("gives the first line the whole budget unless told", () => {
    // Arrange
    const body = stageBody();
    // Act
    const measure = treeMeasure(body, 742);
    // Assert
    expect(measure.firstLineBudget).toBe(742);
  });

  it("gives the first line the budget it is told", () => {
    // Arrange
    const body = stageBody();
    // Act
    const measure = treeMeasure(body, 742, 700);
    // Assert
    expect(measure.firstLineBudget).toBe(700);
  });

  it("measures each piece as drawn, in order", () => {
    // Arrange
    const body = stageBody();
    // Act
    const widths = treeMeasure(body, 742).widths([
      { kind: "rails", html: "├── " },
      { kind: "text", html: "1.1 " },
      { kind: "text", html: "<strong>bold</strong> &amp;" },
    ]);
    // Assert — 8px a staged column.
    expect(widths).toEqual([32, 32, 48]);
  });

  it.each([
    ["rails", "mp-connectors"],
    ["text", "mp-content"],
  ] as const)("draws a %s piece in the element it is drawn in", (kind, className) => {
    // Arrange
    const body = stageBody();
    const drawnIn: string[] = [];
    const spy = vi.spyOn(Element.prototype, "getBoundingClientRect").mockImplementation(function (this: Element) {
      drawnIn.push(`${this.parentElement?.className ?? ""} > ${this.className}`);
      return { width: 8 } as DOMRect;
    });
    // Act
    treeMeasure(body, 742).widths([{ kind, html: "x" }]);
    spy.mockRestore();
    // Assert
    expect(drawnIn).toEqual([`mp-line > ${className}`]);
  });

  it("draws its probe in the body as a tree and takes it away after", () => {
    // Arrange
    const body = stageBody();
    const probes: (string | null)[] = [];
    const spy = vi.spyOn(Element.prototype, "getBoundingClientRect").mockImplementation(function (this: Element) {
      probes.push(this.closest(`.${TREE_MEASURE_CLASS}`)?.parentElement === body ? this.closest(".mp-tree")?.className ?? null : null);
      return { width: 8 } as DOMRect;
    });
    // Act
    treeMeasure(body, 742).widths([{ kind: "text", html: "x" }]);
    spy.mockRestore();
    // Assert
    expect([probes, body.querySelector(`.${TREE_MEASURE_CLASS}`)]).toEqual([[`mp-tree ${TREE_MEASURE_CLASS}`], null]);
  });

  it("sets its probe at the scale the zoom glides to, the wider one", () => {
    // Arrange — the page is gliding up to 1.3.
    document.documentElement.style.setProperty(FEED_TEXT_SCALE_PROPERTY, "1.3");
    const body = stageBody();
    const scales: string[] = [];
    const spy = vi.spyOn(Element.prototype, "getBoundingClientRect").mockImplementation(function (this: Element) {
      const probe = this.closest<HTMLElement>(`.${TREE_MEASURE_CLASS}`);
      scales.push(probe?.style.getPropertyValue(FEED_TEXT_SCALE_PROPERTY) ?? "");
      return { width: 8 } as DOMRect;
    });
    // Act
    treeMeasure(body, 742).widths([{ kind: "text", html: "x" }]);
    spy.mockRestore();
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
    // Assert
    expect(scales).toEqual(["1.3"]);
  });

  it("measures each piece as its piece mark draws it", () => {
    // Arrange — the mark draws every piece's text twice.
    const body = stageBody();
    const doubled = (probe: HTMLElement): void => {
      for (const span of probe.querySelectorAll(".mp-content")) span.innerHTML += span.innerHTML;
    };
    // Act
    const widths = treeMeasure(body, 742, 742, doubled).widths([{ kind: "text", html: "ab" }]);
    // Assert — 8px a staged column, four columns drawn.
    expect(widths).toEqual([32]);
  });

  it("answers no width for a piece with no text", () => {
    // Arrange
    const body = stageBody();
    // Act + Assert
    expect(treeMeasure(body, 742).widths([{ kind: "text", html: "" }])).toEqual([0]);
  });

  it("refuses a piece with text that measures no width, recording it through the canonical logger", async () => {
    // Arrange — a page that laid the probe out at no width.
    staged.layout.charPx = 0;
    const capture = captureLogRecords();
    const body = stageBody();
    // Act
    expect(() => treeMeasure(body, 742).widths([{ kind: "text", html: "word" }])).toThrow(/metaprompt tree width unmeasurable/);
    // Assert
    const record = await forwardedRecord(capture, TREE_WIDTH_UNMEASURABLE);
    expect(record).toMatchObject({
      level: { case: "error" },
      context: { reason: "a tree piece with text measured no width", kind: "text", html: "word", width_px: 0 },
    });
  });
});

describe("an unmeasurable tree width is an invariant violation", () => {
  const staged = useTreeLayout();


  /** Measure BODY, and answer the reason the violation was recorded with. */
  async function violation(body: HTMLElement): Promise<string> {
    const capture = captureLogRecords();
    expect(() => measureTreeWidth(body)).toThrow(/metaprompt tree width unmeasurable/);
    const record = await forwardedRecord(capture, TREE_WIDTH_UNMEASURABLE);
    expect(record.level.case).toBe("error");
    const reason = record.context?.reason;
    return typeof reason === "string" ? reason : "";
  }

  it("refuses a body that is not in the document", async () => {
    // Arrange
    const body = stageBody({ detached: true });
    // Act + Assert
    expect(await violation(body)).toBe("the bubble body is not in the document");
  });

  it("refuses a body with no bubble around it", async () => {
    // Arrange
    const body = stageBody({ bubbleClass: "not-a-bubble" });
    // Act + Assert
    expect(await violation(body)).toBe("the body has no bubble around it");
  });

  it("refuses a bubble with no containing block", async () => {
    // Arrange — the document element is the one connected element with no parent.
    const root = document.documentElement;
    root.classList.add("bubble");
    const body = document.createElement("div");
    body.className = "bubble-body";
    document.body.append(body);
    try {
      // Act + Assert
      expect(await violation(body)).toBe("the bubble has no containing block");
    } finally {
      root.classList.remove("bubble");
    }
  });

  it("refuses a containing block with no width", async () => {
    // Arrange
    staged.layout.containingPx = 0;
    const body = stageBody();
    // Act + Assert
    expect(await violation(body)).toBe("the bubble's containing block has no width");
  });

  it("refuses a max-width that does not resolve", async () => {
    // Arrange
    staged.layout.maxWidth = "none";
    const body = stageBody();
    // Act + Assert
    expect(await violation(body)).toBe("the bubble's max-width does not resolve");
  });

  it("refuses a computed length that is not in px", async () => {
    // Arrange — jsdom's own unit-less answer, which no laid-out engine gives.
    const body = stageBody();
    vi.spyOn(window, "getComputedStyle").mockImplementation(
      () => ({ maxWidth: "77%", paddingLeft: "0", paddingRight: "0" }) as unknown as CSSStyleDeclaration,
    );
    // Act + Assert
    expect(await violation(body)).toBe("a computed length is not in px");
    vi.restoreAllMocks();
  });

  it("refuses a scroll box whose gutter measures negative", async () => {
    // Arrange — a clientWidth wider than the offsetWidth.
    staged.layout.scrollbarPx = -4;
    const body = stageBody();
    // Act + Assert
    expect(await violation(body)).toBe("the scroll box's scrollbar gutter measured negative or not finite");
  });

  it("refuses a body with no scroll box", async () => {
    // Arrange — the body hangs straight off the bubble.
    const body = stageBody();
    const scroll = body.parentElement;
    if (scroll === null) throw new Error("no scroll box");
    scroll.replaceWith(body);
    // Act + Assert
    expect(await violation(body)).toBe("the bubble body has no scroll box");
  });

  it("refuses a cap whose content width holds no pixel", async () => {
    // Arrange — a body padding wider than the whole cap.
    staged.layout.bodyPaddingPx = 400;
    const body = stageBody();
    // Act + Assert
    expect(await violation(body)).toBe("the bubble's content width at its cap holds no pixel");
  });

  it("refuses to follow the column on a page with no ResizeObserver", async () => {
    // Arrange
    vi.stubGlobal("ResizeObserver", undefined);
    const capture = captureLogRecords();
    const { bubble: el } = drawBubble({
      role: "response",
      variant: "response",
      content: [markdownSlot("prose", treeProse(TREE))],
      capLines: "feed",
    });
    // Act — the attach is where the tree first paints and the observer is armed;
    // jsdom reports a custom element reaction's throw rather than rethrowing it.
    const reported: unknown[] = [];
    const onError = (event: ErrorEvent): void => {
      event.preventDefault();
      reported.push(event.error);
    };
    window.addEventListener("error", onError);
    try {
      mount(el);
    } finally {
      window.removeEventListener("error", onError);
    }
    // Assert
    expect(reported).toHaveLength(1);
    const record = await forwardedRecord(capture, TREE_WIDTH_UNMEASURABLE);
    expect(record.context).toMatchObject({
      reason: "the page has no ResizeObserver to follow the column's width",
    });
  });
});

describe("proseHtml", () => {
  it("draws a plain block as markdown", () => {
    // Act + Assert
    expect(proseHtml(plainProse("**done**"), () => columnMeasure(80))).toContain("<strong>done</strong>");
  });

  it("draws a tree block as the tree, wrapped to the budget", () => {
    // Act
    const html = proseHtml(servedProse("1 🔧 Fixed it\n└── 1.1 x"), () => columnMeasure(80));
    // Assert
    expect(html).toMatch(/^<div class="mp-tree">.*<\/div>$/s);
  });

  it("draws the blocks in the order they were served", () => {
    // Arrange — prose, then a tree, then prose.
    const prose = create(ParsedProseSchema, {
      blocks: [
        { block: { case: "plain", value: { markdown: "before" } } },
        ...servedProse("1 🔧 Fixed it\n└── 1.1 x").blocks,
        { block: { case: "plain", value: { markdown: "after" } } },
      ],
    });
    const host = document.createElement("div");
    // Act
    host.innerHTML = proseHtml(prose, () => columnMeasure(80));
    // Assert
    expect([...host.children].map((c) => c.className || c.tagName)).toEqual(["P", "mp-tree", "P"]);
  });

  it("draws a prompt's entries as the tree their labels make", () => {
    // Arrange
    const host = document.createElement("div");
    // Act
    host.innerHTML = proseHtml(promptProse("3.1 - yes"), () => columnMeasure(80));
    // Assert
    const tree = host.querySelector(".mp-entry-tree");
    expect([tree?.classList.contains("mp-tree"), tree?.querySelector('.mp-entry[data-entry-label="3.1"]') !== null]).toEqual([true, true]);
  });

  it("measures no budget for prose with no tree", () => {
    // Arrange
    const measure = vi.fn(() => columnMeasure(80));
    // Act
    proseHtml(plainProse("hello"), measure);
    // Assert
    expect(measure).not.toHaveBeenCalled();
  });

  it("refuses a block with no arm, recording it through the canonical logger", async () => {
    // Arrange
    const capture = captureLogRecords();
    const prose = create(ParsedProseSchema, { blocks: [{}] });
    // Act
    expect(() => proseHtml(prose, () => columnMeasure(80))).toThrow(/bubble body invariant/);
    // Assert
    const record = await forwardedRecord(capture, BODY_INVARIANT);
    expect(record.level.case).toBe("error");
  });
});

describe("proseCharacters", () => {
  it("counts the characters of the served source", () => {
    // Act + Assert
    expect(proseCharacters(plainProse("hello\n"))).toBe(6);
  });

  it("refuses prose served without its source", () => {
    // Act + Assert
    expect(() => proseCharacters(create(ParsedProseSchema, {}))).toThrow(MalformedView);
  });
});

describe("proseSource", () => {
  it("answers the served source", () => {
    // Act + Assert
    expect(proseSource(plainProse("hello\n"))).toBe("hello\n");
  });

  it("refuses prose served without its source", () => {
    // Act + Assert
    expect(() => proseSource(create(ParsedProseSchema, {}))).toThrow(MalformedView);
  });
});

describe("unparsedProse", () => {
  it.each([
    { name: "one line", markdown: "hello", want: ["hello"] },
    { name: "a trailing newline, dropped from the block", markdown: "hello\n", want: ["hello"] },
    { name: "only whitespace, as no block", markdown: "  \n", want: [] },
    { name: "a tree, as one plain block rather than a tree", markdown: "1 🔧 A\n└── 1.1 b", want: ["1 🔧 A\n└── 1.1 b"] },
  ])("holds $name", ({ markdown, want }) => {
    // Act
    const prose = unparsedProse(markdown);
    // Assert
    expect([prose.blocks.map((b) => (b.block.case === "plain" ? b.block.value.markdown : b.block.case)), proseSource(prose)]).toEqual([
      want,
      markdown,
    ]);
  });
});

describe("proseNeedsWidth", () => {
  it.each([
    { name: "a bare tree", markdown: TREE, want: true },
    { name: "a fenced tree", markdown: ["```", TREE, "```"].join("\n"), want: true },
    { name: "plain prose", markdown: "**done**, nothing tree-shaped", want: false },
  ])("says whether $name needs a measured width", ({ markdown, want }) => {
    // Act + Assert
    expect(proseNeedsWidth(servedProse(markdown))).toBe(want);
  });

  it("says a prompt's run of entries needs a measured width", () => {
    // Arrange
    const prose = promptProse("3.1 - a\n4.2 - **b**\n5.5.1 - c");
    // Act + Assert
    expect([prose.blocks.map((b) => b.block.case), proseNeedsWidth(prose)]).toEqual([["entries"], true]);
  });
});

describe("the bubble body", () => {
  it("is the custom element that knows when it joins the document", () => {
    // Arrange / Act
    const body = createBubbleBody();
    // Assert
    expect([body.localName, body.className]).toEqual([BUBBLE_BODY_TAG, "bubble-body"]);
  });

  it("runs its hooks every time it joins the document", () => {
    // Arrange
    const body = createBubbleBody();
    let runs = 0;
    body.onConnect(() => runs++);
    // Act
    document.body.append(body);
    document.body.prepend(body);
    // Assert — an attach and a move.
    expect(runs).toBe(2);
  });
});

/** A response bubble holding one markdown slot of MARKDOWN, and that slot. */
function slotted(markdown: string): { bubble: HTMLElement; slot: HTMLElement } {
  const slot = markdownSlot("prose", servedProse(markdown));
  const { bubble } = drawBubble({ role: "response", variant: "response", content: [slot], capLines: "feed" });
  return { bubble, slot };
}

describe("markdown slots", () => {
  it("wears the slot attribute the pipeline finds it by", () => {
    // Arrange / Act
    const slot = markdownSlot("prose", plainProse("**done**"));
    // Assert
    expect(slot.hasAttribute(MARKDOWN_SLOT_ATTRIBUTE)).toBe(true);
  });

  it("draws nothing of its own until a body paints it", () => {
    // Arrange / Act
    const slot = markdownSlot("prose", plainProse("**done**"));
    // Assert
    expect(slot.childNodes).toHaveLength(0);
  });

  it("is painted as markdown by paintBody", () => {
    // Arrange
    const body = createBubbleBody();
    const slot = markdownSlot("prose", plainProse("**done**"));
    // Act
    paintBody(body, [slot]);
    // Assert
    expect(slot.querySelector("strong")?.textContent).toBe("done");
  });

  it("paints every slot of the content, nested ones included", () => {
    // Arrange
    const body = createBubbleBody();
    const wrapper = document.createElement("div");
    const nested = markdownSlot("nested", plainProse("*deep*"));
    wrapper.append(nested);
    // Act
    paintBody(body, [markdownSlot("top", plainProse("top")), wrapper]);
    // Assert
    expect(nested.querySelector("em")?.textContent).toBe("deep");
  });

  it("applies its mark to the painted markdown", () => {
    // Arrange
    const body = createBubbleBody();
    const slot = markdownSlot("prose", plainProse("a b"), (rendered) => {
      rendered.querySelector("p")?.classList.add("marked");
    });
    // Act
    paintBody(body, [slot]);
    // Assert
    expect(slot.querySelector("p.marked")).not.toBeNull();
  });

  it("keeps its mark across a repaint of the same slot", () => {
    // Arrange
    const body = createBubbleBody();
    const mark = (rendered: HTMLElement): void => {
      rendered.querySelector("p")?.classList.add("marked");
    };
    const slot = markdownSlot("prose", plainProse("one"), mark);
    paintBody(body, [slot]);
    // Act
    paintBody(body, [markdownSlot("prose", plainProse("two"), mark)]);
    // Assert
    expect(slot.querySelector("p.marked")?.textContent).toBe("two");
  });

  it("drops its mark when the repainting slot carries none", () => {
    // Arrange
    const body = createBubbleBody();
    const slot = markdownSlot("prose", plainProse("one"), (rendered) => {
      rendered.querySelector("p")?.classList.add("marked");
    });
    paintBody(body, [slot]);
    // Act
    paintBody(body, [markdownSlot("prose", plainProse("two"))]);
    // Assert
    expect(slot.querySelector("p.marked")).toBeNull();
  });

  it("places the content's other nodes untouched, in order", () => {
    // Arrange
    const body = createBubbleBody();
    const badge = document.createElement("span");
    badge.textContent = "plan";
    // Act
    paintBody(body, [badge, markdownSlot("prose", plainProse("text"))]);
    // Assert
    expect(body.firstChild).toBe(badge);
  });
});

describe("a painted tree when the page lands a new feed text scale", () => {
  const staged = useTreeLayout();
  afterEach(() => {
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
  });

  it("re-wraps every line to the budget at the new drawn widths", () => {
    // Arrange — a tree painted at 8px a column.
    const { bubble, slot } = slotted(WIDE_TREE);
    mount(bubble);
    const before = treeLineWidths(slot).length;
    // Act — the text now draws at 12px a column, and the page lands its scale.
    staged.layout.charPx = 12;
    applyFeedTextScale(1.5);
    // Assert — more lines, none past the columns the budget holds at 12px.
    const after = treeLineWidths(slot);
    expect([after.length > before, Math.max(...after) <= stagedCols(staged.layout)]).toEqual([true, true]);
  });

  it("leaves a slot holding no tree as it was painted", () => {
    // Arrange
    const { bubble, slot } = slotted("just prose");
    mount(bubble);
    const painted = slot.firstChild;
    // Act
    applyFeedTextScale(1.5);
    // Assert — the same node: nothing was redrawn.
    expect(slot.firstChild).toBe(painted);
  });
});

/** The page's scale held for a pinch from 1, its frames run by hand (`frame`). */
function pinchPage(): { hold: LiveScale; frame: () => void } {
  const queued: FrameRequestCallback[] = [];
  vi.stubGlobal("requestAnimationFrame", (fn: FrameRequestCallback) => queued.push(fn));
  const scale = pageFeedTextScale(document);
  scale.setRange({ min: 0.5, max: 3 });
  scale.apply(1);
  const hold = scale.beginLive();
  if (hold === null) throw new Error("pinchPage: the page's scale held no pinch");
  return {
    hold,
    frame: () => {
      for (const fn of queued.splice(0)) fn(0);
    },
  };
}

/** How many pieces a probe measured while FN ran. */
function probedDuring(fn: () => void): number {
  let probed = 0;
  // eslint-disable-next-line @typescript-eslint/unbound-method -- called bound below
  const staged = Element.prototype.getBoundingClientRect;
  const spy = vi.spyOn(Element.prototype, "getBoundingClientRect").mockImplementation(function (this: Element) {
    if (this.closest(`.${TREE_MEASURE_CLASS}`) !== null) probed += 1;
    return staged.call(this);
  });
  try {
    fn();
  } finally {
    spy.mockRestore();
  }
  return probed;
}

describe("the measure a tree wraps by, kept in a slot's piece widths", () => {
  useTreeLayout();
  let pinch: { hold: LiveScale; frame: () => void } | null = null;
  afterEach(() => {
    pinch?.hold.end();
    pinch = null;
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
  });

  it("keeps each probed width with the scale it was measured at", () => {
    // Arrange
    applyFeedTextScale(1.25);
    const body = stageBody();
    const known: PieceWidths = new Map();
    // Act
    treeMeasure(body, 742, 742, undefined, known).widths([{ kind: "text", html: "abcd" }]);
    // Assert
    expect([...known.values()]).toEqual([{ px: 32, scale: 1.25 }]);
  });

  it("answers a kept piece scaled to the live scale, probing nothing", () => {
    // Arrange
    const body = stageBody();
    const known: PieceWidths = new Map([["text\u0000abcd", { px: 32, scale: 1 }]]);
    pinch = pinchPage();
    pinch.hold.draw(1.5);
    pinch.frame();
    let widths: number[] = [];
    // Act
    const probed = probedDuring(() => {
      widths = treeMeasure(body, 742, 742, undefined, known).widths([{ kind: "text", html: "abcd" }]);
    });
    // Assert
    expect([widths, probed]).toEqual([[48], 0]);
  });

  it("probes a piece it never kept at the live scale, and keeps it", () => {
    // Arrange
    const body = stageBody();
    const known: PieceWidths = new Map();
    pinch = pinchPage();
    pinch.hold.draw(1.5);
    pinch.frame();
    const scales: string[] = [];
    // eslint-disable-next-line @typescript-eslint/unbound-method -- called bound below
    const staged = Element.prototype.getBoundingClientRect;
    const spy = vi.spyOn(Element.prototype, "getBoundingClientRect").mockImplementation(function (this: Element) {
      scales.push(this.closest<HTMLElement>(`.${TREE_MEASURE_CLASS}`)?.style.getPropertyValue(FEED_TEXT_SCALE_PROPERTY) ?? "");
      return staged.call(this);
    });
    // Act
    treeMeasure(body, 742, 742, undefined, known).widths([{ kind: "text", html: "abcd" }]);
    spy.mockRestore();
    // Assert
    expect([scales, [...known.values()]]).toEqual([["1.5"], [{ px: 32, scale: 1.5 }]]);
  });

  it("probes every piece when no slot keeps them, pinch or not", () => {
    // Arrange
    const body = stageBody();
    pinch = pinchPage();
    pinch.hold.draw(1.5);
    pinch.frame();
    // Act
    const probed = probedDuring(() => {
      treeMeasure(body, 742).widths([{ kind: "text", html: "abcd" }]);
    });
    // Assert
    expect(probed).toBe(1);
  });
});

describe("scaledPx", () => {
  it.each([
    { name: "grows a width with a larger scale", measured: { px: 32, scale: 1 }, scale: 1.5, want: 48 },
    { name: "shrinks a width with a smaller scale", measured: { px: 48, scale: 1.5 }, scale: 1, want: 32 },
    { name: "keeps a width at the scale it was measured at", measured: { px: 30, scale: 1.2 }, scale: 1.2, want: 30 },
  ])("$name", ({ measured, scale, want }) => {
    // Act
    const px = scaledPx(measured, scale);
    // Assert
    expect(px).toBeCloseTo(want);
  });
});

describe("a painted tree while a pinch draws the scale live", () => {
  const staged = useTreeLayout();
  let pinch: { hold: LiveScale; frame: () => void } | null = null;
  afterEach(() => {
    pinch?.hold.end();
    pinch = null;
    document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
  });

  /** A wide tree painted at scale 1, 8px a column, with its body, held for a pinch. */
  function paintedWide(): { slot: HTMLElement; body: Element } {
    const { bubble, slot } = slotted(WIDE_TREE);
    mount(bubble);
    const body = slot.closest(BUBBLE_BODY_TAG);
    if (body === null) throw new Error("no body");
    pinch = pinchPage();
    return { slot, body };
  }

  /** The columns a line holds at 12px a column: the live scale 1.5 over 8px. */
  const liveCols = (): number => stagedCols({ ...staged.layout, charPx: 12 });

  it("re-wraps a tree in view to the live scale at each frame", () => {
    // Arrange
    const { slot, body } = paintedWide();
    fireIntersection(body, true);
    const before = treeLineWidths(slot).length;
    // Act
    pinch!.hold.draw(1.5);
    pinch!.frame();
    // Assert — more lines, none past the columns the budget holds at the live scale.
    const after = treeLineWidths(slot);
    expect([after.length > before, Math.max(...after) <= liveCols()]).toEqual([true, true]);
  });

  it("hangs a wrap line's pad as wide as its label draws at the live scale", () => {
    // Arrange
    const { slot, body } = paintedWide();
    fireIntersection(body, true);
    // Act
    pinch!.hold.draw(1.5);
    pinch!.frame();
    // Assert — the root's label "1 " is two columns, 12px each live.
    expect(slot.querySelector<HTMLElement>(".mp-label-pad")?.style.width).toBe("24px");
  });

  it("re-wraps at each frame without measuring a piece", () => {
    // Arrange
    const { body } = paintedWide();
    fireIntersection(body, true);
    // Act
    const probed = probedDuring(() => {
      pinch!.hold.draw(1.5);
      pinch!.frame();
    });
    // Assert
    expect(probed).toBe(0);
  });

  it("leaves a tree out of view as it was wrapped", () => {
    // Arrange
    const { slot } = paintedWide();
    const painted = slot.innerHTML;
    // Act
    pinch!.hold.draw(1.5);
    pinch!.frame();
    // Assert
    expect(slot.innerHTML).toBe(painted);
  });

  it("re-wraps a tree that comes into view mid-pinch", () => {
    // Arrange
    const { slot, body } = paintedWide();
    pinch!.hold.draw(1.5);
    pinch!.frame();
    // Act
    fireIntersection(body, true);
    // Assert
    expect(Math.max(...treeLineWidths(slot)) <= liveCols()).toBe(true);
  });

  it("leaves a tree that comes into view after the pinch as it was wrapped", () => {
    // Arrange
    const { slot, body } = paintedWide();
    pinch!.hold.end();
    pinch = null;
    const painted = slot.innerHTML;
    // Act
    fireIntersection(body, true);
    // Assert
    expect(slot.innerHTML).toBe(painted);
  });

  it("re-wraps to the measured widths when the pinch ends", () => {
    // Arrange — the page now draws 10px a column at the settled scale.
    const { slot, body } = paintedWide();
    fireIntersection(body, true);
    pinch!.hold.draw(1.5);
    pinch!.frame();
    staged.layout.charPx = 10;
    // Act
    pinch!.hold.end();
    pinch = null;
    // Assert — fitted to 10px a column, wider lines than the live 12px allowed.
    const after = treeLineWidths(slot);
    expect([Math.max(...after) <= stagedCols(staged.layout), Math.max(...after) > liveCols()]).toEqual([true, true]);
  });

  it("refuses a page with no IntersectionObserver, recording it through the canonical logger", async () => {
    // Arrange — a fresh page, so its view observer is made anew.
    tearDownPage();
    vi.stubGlobal("IntersectionObserver", undefined);
    const capture = captureLogRecords();
    const { bubble } = slotted(TREE);
    const reported: unknown[] = [];
    const onError = (event: ErrorEvent): void => {
      event.preventDefault();
      reported.push(event.error);
    };
    window.addEventListener("error", onError);
    // Act
    try {
      mount(bubble);
    } finally {
      window.removeEventListener("error", onError);
      vi.unstubAllGlobals();
      tearDownPage();
    }
    // Assert
    expect(reported).toHaveLength(1);
    const record = await forwardedRecord(capture, BODY_INVARIANT);
    expect(record.context).toMatchObject({ reason: "the page has no IntersectionObserver to see which trees are in view" });
  });
});

describe("a slot holding a tree paints once the bubble is laid out", () => {
  const staged = useTreeLayout();

  it("paints plain prose at once, detached", () => {
    // Arrange / Act
    const { slot } = slotted("**done**");
    // Assert
    expect(slot.querySelector("strong")).not.toBeNull();
  });

  it("paints nothing of a tree while the bubble is detached", () => {
    // Arrange / Act
    const { slot } = slotted(TREE);
    // Assert
    expect(slot.childNodes).toHaveLength(0);
  });

  it("paints the tree the moment the bubble is attached", () => {
    // Arrange
    const { bubble, slot } = slotted(TREE);
    // Act
    mount(bubble);
    // Assert
    expect(slot.querySelector(".mp-tree")).not.toBeNull();
  });

  it("waits while the bubble is attached but hidden", () => {
    // Arrange
    const { bubble, slot } = slotted(TREE);
    bubble.hidden = true;
    // Act
    mount(bubble);
    // Assert
    expect(slot.querySelector(".mp-tree")).toBeNull();
  });

  it("paints a hidden bubble's tree when the bubble is shown and its column resizes", () => {
    // Arrange
    vi.useFakeTimers({ toFake: ["requestAnimationFrame"] });
    const { bubble, slot } = slotted(TREE);
    bubble.hidden = true;
    const column = mount(bubble);
    // Act
    bubble.hidden = false;
    fireResize(column);
    vi.runOnlyPendingTimers();
    vi.useRealTimers();
    // Assert
    expect(slot.querySelector(".mp-tree")).not.toBeNull();
  });

  it("waits while the bubble's column has no width, and records no violation", async () => {
    // Arrange
    const capture = captureLogRecords();
    staged.layout.containingPx = 0;
    const { bubble, slot } = slotted(TREE);
    // Act
    mount(bubble);
    // Assert
    expect(slot.querySelector(".mp-tree")).toBeNull();
    capture.logger.flush();
    await Promise.resolve();
    expect(capture.sent.filter((r) => r.operation === "bubble.body.tree-width-unmeasurable")).toEqual([]);
  });

  it("paints the tree once the column gains width", () => {
    // Arrange
    vi.useFakeTimers({ toFake: ["requestAnimationFrame"] });
    staged.layout.containingPx = 0;
    const { bubble, slot } = slotted(TREE);
    const column = mount(bubble);
    // Act
    staged.layout.containingPx = 1000;
    fireResize(column);
    vi.runOnlyPendingTimers();
    vi.useRealTimers();
    // Assert
    expect(slot.querySelector(".mp-tree")).not.toBeNull();
  });

  it("records the deferral at debug", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    // Act
    slotted(TREE);
    // Assert
    const record = await forwardedRecord(capture, "bubble.body.paint-deferred");
    expect(record.context).toMatchObject({ connected: false });
  });

  it("does not measure a column that went hidden under a painted tree", () => {
    // Arrange
    vi.useFakeTimers({ toFake: ["requestAnimationFrame"] });
    const { bubble } = slotted(TREE);
    const column = mount(bubble);
    // Act — the column is hidden: it has no box, and no width to wrap to.
    column.hidden = true;
    fireResize(column);
    // Assert
    expect(() => vi.runOnlyPendingTimers()).not.toThrow();
    vi.useRealTimers();
  });
});

describe("revealSlot", () => {
  /** A body painted with one slot of MARKDOWN; answers both. */
  function painted(markdown: string): { body: BubbleBody; slot: HTMLElement } {
    const body = createBubbleBody();
    const [slot] = paintBody(body, [markdownSlot("prose", servedProse(markdown))]);
    return { body, slot: slot as HTMLElement };
  }

  it("shows only the first characters of the rendered text", () => {
    // Arrange
    const { body, slot } = painted("hello world");
    // Act
    revealSlot(body, slot, 5);
    // Assert
    expect(slot.textContent?.trim()).toBe("hello");
  });

  it("shows the whole text again when the reveal is cleared", () => {
    // Arrange
    const { body, slot } = painted("hello world");
    revealSlot(body, slot, 5);
    // Act
    revealSlot(body, slot, undefined);
    // Assert
    expect(slot.textContent?.trim()).toBe("hello world");
  });

  it("never draws a half-typed construct as its raw syntax", () => {
    // Arrange
    const { body, slot } = painted("**bold** text");
    // Act
    revealSlot(body, slot, 2);
    // Assert
    expect([slot.querySelector("strong")?.textContent, slot.textContent?.includes("*")]).toEqual(["bo", false]);
  });

  it("keeps the cut when the slot repaints with a new source", () => {
    // Arrange
    const { body, slot } = painted("hello world");
    revealSlot(body, slot, 3);
    // Act
    paintBody(body, [markdownSlot("prose", plainProse("hello there"))]);
    // Assert
    expect(slot.textContent?.trim()).toBe("hel");
  });

  it("keeps an unchanged leading paragraph's node across a repaint while cut", () => {
    // Arrange
    const { body, slot } = painted("first\n\nsec");
    revealSlot(body, slot, 7);
    const first = slot.firstElementChild;
    // Act
    paintBody(body, [markdownSlot("prose", plainProse("first\n\nsecond"))]);
    // Assert
    expect(slot.firstElementChild).toBe(first);
  });

  it("refuses an element that is not a slot of this body, and records it", async () => {
    // Arrange
    const capture = captureLogRecords();
    const body = createBubbleBody();
    const stranger = markdownSlot("prose", plainProse("elsewhere"));
    // Act + Assert
    expect(() => revealSlot(body, stranger, 1)).toThrow(/bubble body invariant/);
    const record = await forwardedRecord(capture, BODY_INVARIANT);
    expect(record.context).toMatchObject({
      reason: "a reveal named an element that is not a markdown slot of this body",
    });
  });

  it("leaves the generation alone", () => {
    // Arrange
    const { body, slot } = painted("one");
    const before = paintGeneration(body);
    // Act
    revealSlot(body, slot, 1);
    // Assert
    expect(paintGeneration(body)).toBe(before);
  });
});

describe("slotText", () => {
  it("answers the whole rendered text while the slot is cut", () => {
    // Arrange
    const body = createBubbleBody();
    const [slot] = paintBody(body, [markdownSlot("prose", plainProse("**hello** world"))]);
    revealSlot(body, slot as HTMLElement, 2);
    // Act
    const text = slotText(slot as HTMLElement);
    // Assert
    expect(text?.trim()).toBe("hello world");
  });
});

describe("a revealing slot holding a tree", () => {
  useTreeLayout();

  it("has no text before it paints", () => {
    // Arrange / Act
    const { slot } = slotted(TREE);
    // Assert
    expect(slotText(slot)).toBeUndefined();
  });

  it("runs a paint waiter once the tree paints", () => {
    // Arrange
    const { bubble, slot } = slotted(TREE);
    const ran = vi.fn();
    whenSlotPainted(slot, ran);
    // Act
    mount(bubble);
    // Assert
    expect(ran).toHaveBeenCalledTimes(1);
  });

  it("applies a reveal set before the paint to the paint itself", () => {
    // Arrange
    const { bubble, slot } = slotted(TREE);
    const body = slot.parentElement as BubbleBody;
    revealSlot(body, slot, 4);
    // Act
    mount(bubble);
    // Assert
    expect(slot.textContent?.replace(/\s/g, "")).toBe("Resp");
  });
});

describe("paintBody", () => {
  it("refuses a body the pipeline did not make, and records it", async () => {
    // Arrange — a bare element of the body's tag has no painter.
    createBubbleBody();
    const capture = captureLogRecords();
    const bare = document.createElement(BUBBLE_BODY_TAG) as BubbleBody;
    // Act + Assert
    expect(() => paintBody(bare, [])).toThrow(/bubble body invariant/);
    const record = await forwardedRecord(capture, BODY_INVARIANT);
    expect(record.context).toMatchObject({ reason: "a bubble body was painted that has no painter" });
  });
});

describe("paintBody: a repaint is in place", () => {
  it("keeps a slot of the same class and repaints it with the new source", () => {
    // Arrange
    const body = createBubbleBody();
    const [slot] = paintBody(body, [markdownSlot("prose", plainProse("one"))]);
    // Act
    const [again] = paintBody(body, [markdownSlot("prose", plainProse("**two**"))]);
    // Assert
    expect([again, slot.textContent?.trim()]).toEqual([slot, "two"]);
  });

  it("keeps an unchanged paragraph's node across the repaint", () => {
    // Arrange
    const body = createBubbleBody();
    const [slot] = paintBody(body, [markdownSlot("prose", plainProse("first\n\nsec"))]);
    const first = (slot as HTMLElement).firstElementChild;
    // Act
    paintBody(body, [markdownSlot("prose", plainProse("first\n\nsecond"))]);
    // Assert
    expect((slot as HTMLElement).firstElementChild).toBe(first);
  });

  it("takes a slot of another class as the new content's own", () => {
    // Arrange
    const body = createBubbleBody();
    const [slot] = paintBody(body, [markdownSlot("prose", plainProse("one"))]);
    // Act
    const [again] = paintBody(body, [markdownSlot("plan-prose", plainProse("one"))]);
    // Assert
    expect(again).not.toBe(slot);
  });

  it("never keeps a stale non-slot node, whose listeners belong to the old push", () => {
    // Arrange
    const body = createBubbleBody();
    const badge = document.createElement("span");
    paintBody(body, [badge]);
    const fresh = document.createElement("span");
    // Act
    const [drawn] = paintBody(body, [fresh]);
    // Assert
    expect(drawn).toBe(fresh);
  });

  it("takes the body's next paint generation", () => {
    // Arrange
    const body = createBubbleBody();
    const before = paintGeneration(body);
    // Act
    paintBody(body, []);
    // Assert
    expect(paintGeneration(body)).toBe(before + 1);
  });

});

describe("isBubbleBody", () => {
  it("knows a body this pipeline made", () => {
    expect(isBubbleBody(createBubbleBody())).toBe(true);
  });

  it("refuses any other element", () => {
    expect(isBubbleBody(document.createElement("div"))).toBe(false);
  });
});

describe("observeContainingBlock: the one observer of a bubble's column", () => {
  it("hands the bubble's parent to the callback once the frame comes", () => {
    // Arrange
    vi.useFakeTimers({ toFake: ["requestAnimationFrame"] });
    const body = stageBody();
    const column = body.closest(".bubble")!.parentElement!;
    const rewrap = vi.fn();
    observeContainingBlock(body, rewrap);

    // Act
    fireResize(column);
    vi.runOnlyPendingTimers();
    vi.useRealTimers();

    // Assert
    expect(rewrap.mock.calls).toEqual([[column]]);
  });

  it("coalesces a burst of resizes into one call", () => {
    // Arrange
    vi.useFakeTimers({ toFake: ["requestAnimationFrame"] });
    const body = stageBody();
    const column = body.closest(".bubble")!.parentElement!;
    const rewrap = vi.fn();
    observeContainingBlock(body, rewrap);

    // Act
    fireResize(column);
    fireResize(column);
    vi.runOnlyPendingTimers();
    vi.useRealTimers();

    // Assert
    expect(rewrap).toHaveBeenCalledTimes(1);
  });

  it("refuses a body in no bubble, and records it at error", async () => {
    // Arrange
    const capture = captureLogRecords();
    const body = document.createElement("div");
    document.body.append(body);

    // Act
    const observe = (): ResizeObserver => observeContainingBlock(body, vi.fn());

    // Assert
    expect(observe).toThrow();
    const record = await forwardedRecord(capture, TREE_WIDTH_UNMEASURABLE);
    expect(record.level.case).toBe("error");
  });
});

describe("isMarkdownSlot", () => {
  it.each([
    ["a markdown slot", () => markdownSlot("prose", plainProse("hi")), true],
    ["an element that only wears the slot attribute", () => {
      const el = document.createElement("div");
      el.setAttribute(MARKDOWN_SLOT_ATTRIBUTE, "");
      return el;
    }, false],
    ["a text node", () => document.createTextNode("hi"), false],
    ["nothing", () => undefined, false],
  ])("answers %s", (_name, make, want) => {
    // Act / Assert
    expect(isMarkdownSlot(make())).toBe(want);
  });
});

describe("addSlotMark", () => {
  /** Paint SLOT alone into a fresh body, answering the live slot. */
  function paintAlone(slot: HTMLElement): HTMLElement {
    const body = createBubbleBody();
    document.body.append(body);
    return paintBody(body, [slot])[0] as HTMLElement;
  }

  it("marks every paint of a slot that had no mark", () => {
    // Arrange
    const slot = markdownSlot("prose", plainProse("hi"));
    addSlotMark(slot, (rendered) => rendered.querySelector("p")?.setAttribute("data-added", ""));
    // Act
    const live = paintAlone(slot);
    // Assert
    expect(live.querySelector("p")?.hasAttribute("data-added")).toBe(true);
  });

  it("runs after the slot kind's own mark, keeping both", () => {
    // Arrange
    const order: string[] = [];
    const slot = markdownSlot("prose", plainProse("hi"), () => order.push("own"));
    addSlotMark(slot, () => order.push("added"));
    // Act
    paintAlone(slot);
    // Assert
    expect(order).toEqual(["own", "added"]);
  });

  it("is carried to the live slot by a repaint in place", () => {
    // Arrange
    const body = createBubbleBody();
    document.body.append(body);
    const [live] = paintBody(body, [markdownSlot("prose", plainProse("before"))]);
    const next = markdownSlot("prose", plainProse("after"));
    addSlotMark(next, (rendered) => rendered.querySelector("p")?.setAttribute("data-added", ""));
    // Act
    const [repainted] = paintBody(body, [next]);
    // Assert
    expect([repainted === live, (repainted as HTMLElement).querySelector("p")?.hasAttribute("data-added")]).toEqual([true, true]);
  });

  it("refuses an element that is not a markdown slot, recording it through the canonical logger", async () => {
    // Arrange
    const capture = captureLogRecords();
    const el = document.createElement("div");
    el.className = "not-a-slot";
    // Act
    expect(() => addSlotMark(el, () => undefined)).toThrow(/bubble body invariant/);
    // Assert
    const record = await forwardedRecord(capture, BODY_INVARIANT);
    expect([record.level.case, record.context?.slot]).toEqual(["error", "not-a-slot"]);
  });
});

/**
 * A piece mark widens what it marks after the wrap, as a workspace mention
 * drawn in place of a smaller code span does, so the wrap must fit each line
 * at the widths the mark draws.
 */
describe("measureSlotPiecesMarked", () => {
  const staged = useTreeLayout();
  /** A branch whose code span opens a run of short words far past the budget. */
  const CODE_TREE = ["1 🌳 Root", `└── 1.1 \`ws\` ${"aa ".repeat(40).trimEnd()}`].join("\n");
  /** The columns the mark adds to every code span it draws. */
  const WIDENING = 10;
  /** Draw every code span WIDENING columns wider, as the mark would. */
  const widenCode = (rendered: HTMLElement): void => {
    for (const code of rendered.querySelectorAll("code")) code.textContent = `${code.textContent ?? ""}${"x".repeat(WIDENING)}`;
  };

  /** A response bubble whose one slot holds PROSE, its pieces measured by MARK unless none, mounted unless it repaints PREVIOUS. */
  function marked(prose: string, mark: ((rendered: HTMLElement) => void) | null, previous?: HTMLElement): { bubble: HTMLElement; slot: HTMLElement } {
    const slot = markdownSlot("prose", servedProse(prose));
    if (mark !== null) measureSlotPiecesMarked(slot, mark);
    const { bubble } = drawBubble({ role: "response", variant: "response", content: [slot], capLines: "feed" }, previous);
    if (previous === undefined) mount(bubble);
    return { bubble, slot: bubble.querySelector<HTMLElement>(".prose") ?? slot };
  }

  /** The drawn width, in columns, of the branch line holding the code span. */
  const codeLineCols = (slot: HTMLElement): number => {
    const line = [...slot.querySelectorAll(".mp-line")].find((l) => l.querySelector("code") !== null);
    if (line === undefined) throw new Error("no drawn line holds the code span");
    return visibleWidth(line.textContent ?? "");
  };

  it("fills the code span's line to the budget when the slot has no piece mark", () => {
    // Act
    const { slot } = marked(CODE_TREE, null);
    // Assert
    expect(codeLineCols(slot)).toBeGreaterThan(stagedCols(staged.layout) - WIDENING);
  });

  it("fits a line at the widths its piece mark draws", () => {
    // Act
    const { slot } = marked(CODE_TREE, widenCode);
    // Assert
    expect(codeLineCols(slot)).toBeLessThanOrEqual(stagedCols(staged.layout) - WIDENING);
  });

  it("keeps the piece mark across a repaint of the same slot", () => {
    // Arrange
    const { bubble } = marked(FITTING_TREE, widenCode);
    // Act
    const { slot } = marked(CODE_TREE, widenCode, bubble);
    // Assert
    expect(codeLineCols(slot)).toBeLessThanOrEqual(stagedCols(staged.layout) - WIDENING);
  });

  it("drops the piece mark when the repainting slot carries none", () => {
    // Arrange
    const { bubble } = marked(CODE_TREE, widenCode);
    // Act
    const { slot } = marked(CODE_TREE, null, bubble);
    // Assert
    expect(codeLineCols(slot)).toBeGreaterThan(stagedCols(staged.layout) - WIDENING);
  });

  it("is refused on an element that is not a markdown slot, through the canonical logger", async () => {
    // Arrange
    const capture = captureLogRecords();
    const plain = document.createElement("div");
    plain.className = "not-a-slot";
    // Act
    expect(() => measureSlotPiecesMarked(plain, widenCode)).toThrow(/bubble body invariant/);
    // Assert
    const record = await forwardedRecord(capture, BODY_INVARIANT);
    expect(record).toMatchObject({ level: { case: "error" }, context: { slot: "not-a-slot" } });
  });
});

describe("repaintSlot", () => {
  it("paints the slot again, running its mark", () => {
    // Arrange
    let marks = 0;
    const body = createBubbleBody();
    document.body.append(body);
    const [live] = paintBody(body, [markdownSlot("prose", plainProse("hi"), () => marks++)]);
    // Act
    repaintSlot(live as HTMLElement);
    // Assert
    expect(marks).toBe(2);
  });

  it("refuses a slot outside any bubble body, recording it through the canonical logger", async () => {
    // Arrange
    const capture = captureLogRecords();
    const slot = markdownSlot("loose", plainProse("hi"));
    document.body.append(slot);
    // Act
    expect(() => repaintSlot(slot)).toThrow(/bubble body invariant/);
    // Assert
    const record = await forwardedRecord(capture, BODY_INVARIANT);
    expect(record).toMatchObject({ level: { case: "error" }, context: { slot: "loose" } });
  });
});

describe("firstLineBudgetPx", () => {
  /** A room of PX. */
  const room = (px: number) => ({ px: () => px });

  it("takes the room off the budget, in whole px", () => {
    // Arrange
    const body = stageBody();
    // Act + Assert
    expect(firstLineBudgetPx(body, 742, room(40.5))).toBe(701);
  });

  it("measures the room inside the body it is handed", () => {
    // Arrange
    const body = stageBody();
    const seen: HTMLElement[] = [];
    // Act
    firstLineBudgetPx(body, 742, { px: (b) => (seen.push(b), 40) });
    // Assert
    expect(seen).toEqual([body]);
  });

  it.each([
    ["no width", 0, "a slot's first-line room measured no width"],
    ["a width that is not a number", Number.NaN, "a slot's first-line room measured no width"],
    ["the whole line", 742, "a slot's first-line room leaves its first line no pixel"],
  ])("records a room measuring %s as unmeasurable, and fails", async (_name, px, reason) => {
    // Arrange
    const body = stageBody();
    const capture = captureLogRecords();
    // Act
    expect(() => firstLineBudgetPx(body, 742, room(px))).toThrow(/metaprompt tree width unmeasurable/);
    // Assert
    const record = await forwardedRecord(capture, TREE_WIDTH_UNMEASURABLE);
    expect(record).toMatchObject({ level: { case: "error" }, context: { reason, budget_px: 742 } });
  });
});

describe("a slot keeping room free at the end of its first line", () => {
  const staged = useTreeLayout();
  /** 400px of room: 50 staged columns. */
  const ROOM = { px: () => 400 };
  /** The columns the first line keeps once the room is taken off the cap. */
  const firstCols = (): number => stagedCols(staged.layout) - 400 / staged.layout.charPx;

  /** A response bubble whose one slot holds PROSE and keeps ROOM (none for null), mounted unless it repaints PREVIOUS. */
  function roomy(prose: ParsedProse | string, room: { px: () => number } | null = ROOM, previous?: HTMLElement): { bubble: HTMLElement; slot: HTMLElement } {
    const slot = markdownSlot("prose", typeof prose === "string" ? servedProse(prose) : prose);
    if (room !== null) reserveSlotFirstLine(slot, room);
    const { bubble } = drawBubble({ role: "response", variant: "response", content: [slot], capLines: "feed" }, previous);
    if (previous === undefined) mount(bubble);
    return { bubble, slot: bubble.querySelector<HTMLElement>(".prose") ?? slot };
  }

  it("fits a tree that opens the slot with its first line short of the room", () => {
    // Act
    const { slot } = roomy(WIDE_TREE);
    // Assert
    expect(treeLineWidths(slot)[0]).toBeLessThanOrEqual(firstCols());
  });

  it("fits the tree's later lines at the whole budget", () => {
    // Act
    const { slot } = roomy(WIDE_TREE);
    // Assert
    expect(Math.max(...treeLineWidths(slot).slice(1))).toBeGreaterThan(firstCols());
  });

  it("fits a tree that does not open the slot at the whole budget", () => {
    // Act — the root line (about 75 columns) is past the first line's room.
    const opening = create(ParsedProseSchema, {
      blocks: [{ block: { case: "plain", value: { markdown: "Some words first." } } }, ...servedProse(WIDE_TREE).blocks],
      source: { markdown: `Some words first.\n\n${WIDE_TREE}` },
    });
    const { slot } = roomy(opening);
    // Assert
    expect(treeLineWidths(slot)[0]).toBeGreaterThan(firstCols());
  });

  it("keeps the room across a repaint of the same slot", () => {
    // Arrange
    const { bubble } = roomy(FITTING_TREE);
    // Act
    const { slot } = roomy(WIDE_TREE, ROOM, bubble);
    // Assert
    expect(treeLineWidths(slot)[0]).toBeLessThanOrEqual(firstCols());
  });

  it("drops the room when the repainting slot keeps none", () => {
    // Arrange
    const { bubble } = roomy(WIDE_TREE);
    // Act
    const { slot } = roomy(WIDE_TREE, null, bubble);
    // Assert
    expect(treeLineWidths(slot)[0]).toBeGreaterThan(firstCols());
  });

  it("is refused on an element that is not a markdown slot, through the canonical logger", async () => {
    // Arrange
    const capture = captureLogRecords();
    const plain = document.createElement("div");
    plain.className = "not-a-slot";
    // Act
    expect(() => reserveSlotFirstLine(plain, ROOM)).toThrow(/bubble body invariant/);
    // Assert
    const record = await forwardedRecord(capture, BODY_INVARIANT);
    expect(record).toMatchObject({ level: { case: "error" }, context: { slot: "not-a-slot" } });
  });
});

/** A shell fence, as the prose a slot paints. */
const SHELL_FENCE = "```bash\nls -la\n```";

/** Served prose of one tree whose one node carries a shell block beneath it. */
function shellTreeProse(): ParsedProse {
  const tree = create(ProseTreeSchema, {
    nodes: [
      {
        id: { index: 0 },
        place: { case: "root", value: { marker: { text: "🔧" } } },
        label: { text: "1" },
        text: { markdown: "Run it" },
        code: [{ language: "bash", body: "ls -la" }],
      },
    ],
  });
  return create(ParsedProseSchema, { blocks: [{ block: { case: "tree", value: tree } }] });
}

describe("proseHtml's code blocks", () => {
  it("draws a plain block's shell fence with a run control when asked for one", () => {
    // Act
    const html = proseHtml(plainProse(SHELL_FENCE), () => columnMeasure(80), { runControl: true });
    // Assert
    expect(html).toContain(CODE_RUN_CLASS);
  });

  it("draws a tree's shell block with a run control when asked for one", () => {
    // Act
    const html = proseHtml(shellTreeProse(), () => columnMeasure(80), { runControl: true });
    // Assert
    expect(html).toContain(CODE_RUN_CLASS);
  });

  it("draws no run control on a plain block's shell fence unless asked for one", () => {
    // Act
    const html = proseHtml(plainProse(SHELL_FENCE), () => columnMeasure(80));
    // Assert
    expect(html).not.toContain(CODE_RUN_CLASS);
  });

  it("draws no run control on a tree's shell block unless asked for one", () => {
    // Act
    const html = proseHtml(shellTreeProse(), () => columnMeasure(80));
    // Assert
    expect(html).not.toContain(CODE_RUN_CLASS);
  });
});

describe("offerShellRuns", () => {
  it("paints a run control on the slot's shell block", () => {
    // Arrange
    const slot = markdownSlot("prose", plainProse(SHELL_FENCE));
    offerShellRuns(slot);
    // Act
    paintBody(createBubbleBody(), [slot]);
    // Assert
    expect(slot.querySelector(`pre.md-code > .${CODE_RUN_CLASS}`)).not.toBeNull();
  });

  it("paints no run control on a slot never offered shell runs", () => {
    // Arrange
    const slot = markdownSlot("prose", plainProse(SHELL_FENCE));
    // Act
    paintBody(createBubbleBody(), [slot]);
    // Assert
    expect(slot.querySelector(`.${CODE_RUN_CLASS}`)).toBeNull();
  });

  it("keeps the run control across a repaint by a slot offered shell runs", () => {
    // Arrange
    const body = createBubbleBody();
    const slot = markdownSlot("prose", plainProse(SHELL_FENCE));
    offerShellRuns(slot);
    paintBody(body, [slot]);
    const next = markdownSlot("prose", plainProse(`${SHELL_FENCE}\n\nafter`));
    offerShellRuns(next);
    // Act
    paintBody(body, [next]);
    // Assert
    expect([slot.querySelector(`.${CODE_RUN_CLASS}`) !== null, slot.textContent?.includes("after")]).toEqual([true, true]);
  });

  it("drops the run control when the repainting slot is not offered shell runs", () => {
    // Arrange
    const body = createBubbleBody();
    const slot = markdownSlot("prose", plainProse(SHELL_FENCE));
    offerShellRuns(slot);
    paintBody(body, [slot]);
    // Act
    paintBody(body, [markdownSlot("prose", plainProse(SHELL_FENCE))]);
    // Assert
    expect(slot.querySelector(`.${CODE_RUN_CLASS}`)).toBeNull();
  });

  it("refuses an element that is not a markdown slot, recording it through the canonical logger", async () => {
    // Arrange
    const capture = captureLogRecords();
    const el = document.createElement("div");
    el.className = "not-a-slot";
    // Act
    expect(() => offerShellRuns(el)).toThrow(/bubble body invariant/);
    // Assert
    const record = await forwardedRecord(capture, BODY_INVARIANT);
    expect([record.level.case, record.context?.slot, record.context?.reason]).toEqual([
      "error",
      "not-a-slot",
      "shell runs were offered in an element that is not a markdown slot",
    ]);
  });
});

describe("requireMarkdownSlot", () => {
  it("accepts a markdown slot", () => {
    // Arrange
    const slot = markdownSlot("prose", plainProse("x"));
    // Act / Assert
    expect(() => requireMarkdownSlot(slot, "a test touched")).not.toThrow();
  });

  it("refuses any other element, recording what was done to it through the canonical logger", async () => {
    // Arrange
    const capture = captureLogRecords();
    const el = document.createElement("div");
    el.className = "not-a-slot";
    // Act
    expect(() => requireMarkdownSlot(el, "a test touched")).toThrow(/bubble body invariant/);
    // Assert
    const record = await forwardedRecord(capture, BODY_INVARIANT);
    expect([record.level.case, record.context?.slot, record.context?.reason]).toEqual([
      "error",
      "not-a-slot",
      "a test touched an element that is not a markdown slot",
    ]);
  });
});
