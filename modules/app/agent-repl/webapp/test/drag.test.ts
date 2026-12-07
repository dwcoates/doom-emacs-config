// @vitest-environment jsdom
// The drag's click guard. See src/drag.ts.
import { afterEach, describe, expect, it, vi } from "vitest";
import { DRAG_THRESHOLD_PX, listAt, pressToDrag, REARRANGED_ATTRIBUTE, swallowTheNextClick, type DragHost, type DragSpec } from "../src/drag.js";
import { settleOwedDragClick } from "./drag-pointer.js";
import { boxRect } from "./dom-rect.js";

/** A second window, in an iframe of this page. */
function otherWindow(): Window {
  const frame = document.createElement("iframe");
  document.body.appendChild(frame);
  const win = frame.contentWindow;
  if (win === null) throw new Error("the iframe has no window");
  return win;
}

/** Whether a click on WIN's body reaches a listener there. */
function clickReaches(win: Window): boolean {
  const reached = vi.fn();
  win.document.body.addEventListener("click", reached);
  const { MouseEvent: WindowMouseEvent } = win as Window & typeof globalThis;
  win.document.body.dispatchEvent(new WindowMouseEvent("click", { bubbles: true }));
  win.document.body.removeEventListener("click", reached);
  return reached.mock.calls.length > 0;
}

afterEach(() => {
  settleOwedDragClick();
  document.body.replaceChildren();
});

describe("the click guard", () => {
  it("swallows the one click a drag leaves behind, then lets clicks through", () => {
    // Act
    swallowTheNextClick(window);

    // Assert
    expect([clickReaches(window), clickReaches(window)]).toEqual([false, true]);
  });

  it("is taken down by the next press, so a release with no click cannot swallow a later one", () => {
    // Arrange
    swallowTheNextClick(window);

    // Act
    window.dispatchEvent(new PointerEvent("pointerdown"));

    // Assert
    expect(clickReaches(window)).toBe(true);
  });

  it("guards only the window the drag happened in", () => {
    // Arrange
    const other = otherWindow();

    // Act
    swallowTheNextClick(window);

    // Assert: the other window's click goes through; this one's is swallowed.
    expect([clickReaches(other), clickReaches(window)]).toEqual([true, false]);
  });

  it("owes one click for one drag, whatever drags came before", () => {
    // Arrange: an earlier drag's guard, taken down by the next drag's press.
    swallowTheNextClick(window);
    window.dispatchEvent(new PointerEvent("pointerdown"));

    // Act
    swallowTheNextClick(window);

    // Assert
    expect([clickReaches(window), clickReaches(window)]).toEqual([false, true]);
  });
});


/** A list element whose box spans TOP to BOTTOM. */
function spanning(top: number, bottom: number): HTMLElement {
  const el = document.createElement("div");
  Object.defineProperty(el, "getBoundingClientRect", {
    value: () => boxRect({ top, height: bottom - top, width: 100 }),
  });
  return el;
}

describe("listAt", () => {
  const own = (list: HTMLElement): DOMRect => list.getBoundingClientRect();

  it("lands in the innermost of the zones the pointer is over", () => {
    // Arrange -- a section's list (0 to 100) holding a subsection (40 to 80).
    const outer = spanning(0, 100);
    const inner = spanning(40, 80);

    // Act / Assert
    expect([listAt([outer, inner], 50, own), listAt([outer, inner], 20, own)]).toEqual([inner, outer]);
  });

  it("lands in a list through the zone it claims", () => {
    // Arrange -- the subsection's rows (60 to 80) claim the whole subsection (40 to 80).
    const outer = spanning(0, 100);
    const rows = spanning(60, 80);
    const subsection = spanning(40, 80);

    // Act
    const got = listAt([outer, rows], 45, (list) => (list === rows ? subsection : list).getBoundingClientRect());

    // Assert
    expect(got).toBe(rows);
  });

  it("lands in the nearest zone when the pointer is over none, the earlier on a tie", () => {
    // Arrange
    const first = spanning(0, 50);
    const second = spanning(0, 50);
    const far = spanning(100, 150);

    // Act / Assert
    expect([listAt([first, second, far], 70, own), listAt([first, far], 90, own)]).toEqual([first, far]);
  });

  it("refuses a drag with no list to land in", () => {
    // Act / Assert
    expect(() => listAt([], 10, own)).toThrow(/invariant/);
  });
});

describe("lifting an item", () => {
  /** A host whose hold is recorded, its copy's layer in the document. */
  function host(): { arrange: DragHost; held: string[] } {
    const held: string[] = [];
    const layer = document.createElement("div");
    document.body.appendChild(layer);
    return { arrange: { hold: { drag: () => held.push("drag"), cancel: () => held.push("cancel") }, layer }, held };
  }

  /** A list holding one item, in the document, and a spec dragging that item with BOXES. */
  function oneItem(boxes: (list: HTMLElement) => HTMLElement[]): { spec: DragSpec; list: HTMLElement } {
    const list = document.createElement("div");
    const item = document.createElement("div");
    list.appendChild(item);
    document.body.appendChild(list);
    return { list, spec: { kind: "test", item, boxes: boxes(list), lists: () => [list], itemsOf: (l) => [...l.children] as HTMLElement[], dropped: () => {} } };
  }

  /** Press SPEC's item and move past the threshold, so it lifts. */
  function lift(arrange: DragHost, spec: DragSpec): void {
    pressToDrag(arrange, spec, new PointerEvent("pointerdown", { clientX: 0, clientY: 0, pointerId: 1, isPrimary: true }));
    window.dispatchEvent(new PointerEvent("pointermove", { clientX: 0, clientY: DRAG_THRESHOLD_PX + 1, pointerId: 1 }));
  }

  it("marks every box the item may move through, so the next draw keeps none of them", () => {
    // Arrange
    const { arrange } = host();
    const other = document.createElement("section");
    const { spec, list } = oneItem((l) => [l, other]);

    // Act
    lift(arrange, spec);
    const marked = [list, other].map((box) => box.getAttribute(REARRANGED_ATTRIBUTE));
    window.dispatchEvent(new KeyboardEvent("keydown", { key: "Escape" }));

    // Assert
    expect(marked).toEqual(["true", "true"]);
  });

  it("refuses a spec that names no box at the press, before holding the drawing", () => {
    // Arrange
    const { arrange, held } = host();
    const { spec } = oneItem(() => []);

    // Act / Assert
    expect(() => lift(arrange, spec)).toThrow("invariant: a test drag names the box it rearranges");
    expect(held).toEqual([]);
  });
});

describe("an item past every item of its list", () => {
  /** A list of A (the item), B, then a tail TAIL no item of the list, laid out 20px apart from 0. */
  function laidOut(endOf: DragSpec["endOf"]): { spec: DragSpec; list: HTMLElement; dropped: (HTMLElement | null)[] } {
    const list = document.createElement("div");
    const [a, b, tail] = ["a", "b", "tail"].map((id) => {
      const el = document.createElement("div");
      el.id = id;
      return el;
    });
    list.append(a, b, tail);
    document.body.appendChild(list);
    [a, b, tail].forEach((el, i) => {
      el.getBoundingClientRect = () => ({ top: i * 20, bottom: i * 20 + 20, height: 20, left: 0, right: 100, width: 100, x: 0, y: i * 20, toJSON: () => ({}) });
    });
    list.getBoundingClientRect = () => ({ top: 0, bottom: 60, height: 60, left: 0, right: 100, width: 100, x: 0, y: 0, toJSON: () => ({}) });
    const dropped: (HTMLElement | null)[] = [];
    const spec: DragSpec = {
      kind: "test",
      item: a,
      boxes: [list],
      lists: () => [list],
      itemsOf: (l) => [...l.children].filter((el) => el.id !== "tail") as HTMLElement[],
      ...(endOf === undefined ? {} : { endOf }),
      dropped: (_l, before) => dropped.push(before),
    };
    return { spec, list, dropped };
  }

  /** Drag SPEC's item from the top to Y, and drop it. */
  function dragTo(spec: DragSpec, y: number): void {
    const layer = document.createElement("div");
    document.body.appendChild(layer);
    const arrange: DragHost = { hold: { drag: () => {}, cancel: () => {} }, layer };
    pressToDrag(arrange, spec, new PointerEvent("pointerdown", { clientX: 0, clientY: 0, pointerId: 1, isPrimary: true }));
    window.dispatchEvent(new PointerEvent("pointermove", { clientX: 0, clientY: y, pointerId: 1 }));
    window.dispatchEvent(new PointerEvent("pointerup", { clientX: 0, clientY: y, pointerId: 1 }));
  }

  it.each([
    { name: "stands just before the element endOf names", endOf: (l: HTMLElement) => l.querySelector<HTMLElement>("#tail"), want: ["b", "a", "tail"] },
    { name: "stands at the list's end when endOf names none", endOf: () => null, want: ["b", "tail", "a"] },
    { name: "stands at the list's end when the spec has no endOf", endOf: undefined, want: ["b", "tail", "a"] },
  ])("$name, and drops after every item", ({ endOf, want }) => {
    // Arrange
    const { spec, list, dropped } = laidOut(endOf);

    // Act
    dragTo(spec, 55);

    // Assert
    expect([[...list.children].map((el) => el.id), dropped]).toEqual([want, [null]]);
  });
});
