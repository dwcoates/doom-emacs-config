// @vitest-environment jsdom
/**
 * The budget a tree wraps to under the workspace's tree-wrap width: the
 * bubble's measured room, narrowed to the columns when one is set, never
 * widened by them.
 */
import { afterEach, describe, expect, it, vi } from "vitest";
import { TREE_WIDTH_UNMEASURABLE, columnsPx, treeBudgetPx } from "../../src/bubble/body.js";
import { setTreeWrapColumns } from "../../src/tree-wrap.js";
import { useTreeLayout } from "../tree-layout.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";

/** The px one rail column draws at in these tests. */
const COLUMN_PX = 8;

afterEach(() => {
  vi.restoreAllMocks();
  setTreeWrapColumns(null);
  document.body.replaceChildren();
});

/** A body in a scroll box in a bubble, attached under its own column. */
function stageBody(): HTMLElement {
  const bubble = document.createElement("div");
  bubble.className = "bubble assistant md";
  const scroll = document.createElement("div");
  scroll.className = "bubble-scroll bubble-box";
  const body = document.createElement("div");
  body.className = "bubble-body";
  scroll.append(body);
  bubble.append(scroll);
  const column = document.createElement("div");
  column.append(bubble);
  document.body.append(column);
  return body;
}

/** Draw every `N ch` box COLUMN_PX per column, as a monospace rail face would. */
function drawColumnsAs(pxPerColumn: number): void {
  const original = Element.prototype.getBoundingClientRect;
  vi.spyOn(Element.prototype, "getBoundingClientRect").mockImplementation(function (this: Element) {
    const width = (this as HTMLElement).style?.width ?? "";
    if (width.endsWith("ch")) return { width: parseInt(width, 10) * pxPerColumn } as DOMRect;
    return original.call(this);
  });
}

describe("columnsPx", () => {
  useTreeLayout();

  it("measures the columns off the rail face, in whole px", () => {
    drawColumnsAs(COLUMN_PX);
    expect(columnsPx(stageBody(), 40)).toBe(40 * COLUMN_PX);
  });

  it("floors a fractional width", () => {
    drawColumnsAs(7.5);
    expect(columnsPx(stageBody(), 5)).toBe(37);
  });

  it("takes its probe away after measuring", () => {
    drawColumnsAs(COLUMN_PX);
    const body = stageBody();
    columnsPx(body, 40);
    expect(body.querySelector(".mp-measure")).toBeNull();
  });

  it("is an invariant violation when the columns measure no width", async () => {
    drawColumnsAs(0);
    const capture = captureLogRecords();
    expect(() => columnsPx(stageBody(), 40)).toThrow(/metaprompt tree width unmeasurable/);
    const record = await forwardedRecord(capture, TREE_WIDTH_UNMEASURABLE);
    expect([record.level.case, record.context]).toEqual([
      "error",
      expect.objectContaining({ reason: "the tree-wrap columns measured no width", columns: 40 }),
    ]);
  });
});

describe("treeBudgetPx", () => {
  useTreeLayout();

  it("is the bubble's measured room when no width is set", () => {
    drawColumnsAs(COLUMN_PX);
    expect(treeBudgetPx(stageBody())).toBe(742);
  });

  it("narrows to the columns when they are narrower than the bubble", () => {
    drawColumnsAs(COLUMN_PX);
    setTreeWrapColumns(40);
    expect(treeBudgetPx(stageBody())).toBe(40 * COLUMN_PX);
  });

  it("never widens past the bubble when the columns are wider", () => {
    drawColumnsAs(COLUMN_PX);
    setTreeWrapColumns(200);
    expect(treeBudgetPx(stageBody())).toBe(742);
  });

  it("is the bubble's room again once the width is cleared", () => {
    drawColumnsAs(COLUMN_PX);
    setTreeWrapColumns(40);
    setTreeWrapColumns(null);
    expect(treeBudgetPx(stageBody())).toBe(742);
  });
});
