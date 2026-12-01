// @vitest-environment jsdom
import { overlayDismissal } from "../../src/overlay/dismiss.js";
import { createControl } from "../../src/control.js";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { HOVER_REVEAL_DELAY_MS, mountRevealLayer, type RevealGeometry } from "../../src/topbar/reveal.js";
import { asAnchor } from "../../src/topbar/strip.js";
import { pointer } from "./fixtures.js";
import { FOCUS_LEFT_COMPOSER, pageFocusLeft } from "../../src/focus-left.js";
import { boxRect } from "../dom-rect.js";
import { cascadedValue, installStylesheet } from "../stylesheet.js";

/** jsdom reports every rect as zero, so geometry is supplied outright. */
const GEOMETRY: RevealGeometry = {
  rectOf: () => ({ left: 0, top: 0, right: 0, bottom: 0, width: 0, height: 0 }),
  viewport: () => ({ width: 1000, height: 800 }),
};

let host: HTMLElement;

beforeEach(() => {
  host = document.createElement("div");
  document.body.replaceChildren(host);
});

/** An anchor the layer can find by name after a redraw. */
function anchor(name: string): HTMLElement {
  const button = createControl();
  button.setAttribute("data-reveal-anchor", name);
  host.append(button);
  return button;
}

const body = (text: string) => (): HTMLElement => {
  const element = document.createElement("div");
  element.textContent = text;
  return element;
};

const panels = (): string[] =>
  Array.from(host.querySelectorAll("[data-reveal]")).map(
    (el) => el.getAttribute("data-reveal") ?? "",
  );

describe("mountRevealLayer: the focus leaving the page", () => {
  it("closes the open reveal when the page's focus leaves it", () => {
    // Arrange
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.open("model", "model", body("options"));

    // Act
    pageFocusLeft().left(FOCUS_LEFT_COMPOSER);

    // Assert
    expect([layer.current(), panels()]).toEqual([null, []]);
    layer.dispose();
  });

  it("stops listening to the page's focus once disposed", () => {
    // Arrange
    const listening = new Set<(why: string) => void>();
    const focusLeft = {
      onLeft: (listener: (why: string) => void) => {
        listening.add(listener);
        return () => void listening.delete(listener);
      },
    };
    const layer = mountRevealLayer(host, focusLeft, GEOMETRY);

    // Act
    layer.dispose();

    // Assert
    expect(listening.size).toBe(0);
  });
});

describe("mountRevealLayer: opening", () => {
  it("ships with nothing open", () => {
    anchor("model");
    expect(mountRevealLayer(host, pageFocusLeft(), GEOMETRY).current()).toBeNull();
  });

  it("draws the named reveal under its anchor", () => {
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.open("model", "model", body("options"));
    expect(panels()).toEqual(["model"]);
  });

  it("holds at most one, so a second open replaces the first", () => {
    anchor("model");
    anchor("context");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.open("model", "model", body("options"));
    layer.open("context", "context", body("breakdown"));
    expect(panels()).toEqual(["context"]);
  });

  it("closes on a second toggle of the same reveal", () => {
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.toggle("model", "model", body("options"));
    layer.toggle("model", "model", body("options"));
    expect(layer.current()).toBeNull();
  });

  it("refuses to open a reveal whose anchor is not drawn", () => {
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.open("warnings", "warnings", body("list"));
    expect(layer.current()).toBeNull();
  });
});

describe("mountRevealLayer: surviving a push", () => {
  it("re-opens from the entry the latest draw registered", () => {
    // ARRANGE: the reader has the model list open.
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.open("model", "model", body("old options"));
    // ACT: a push redraws the strip and re-registers with the new content.
    layer.register("model", "model", body("new options"));
    layer.refresh();
    // ASSERT
    expect(host.querySelector("[data-reveal]")?.textContent).toBe("new options");
  });

  it("closes the reveal when its anchor is gone from the new view", () => {
    // ARRANGE
    const chip = anchor("warnings");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.open("warnings", "warnings", body("list"));
    // ACT: the warnings cleared, so the chip is not drawn any more.
    chip.remove();
    layer.refresh();
    // ASSERT
    expect(layer.current()).toBeNull();
  });

  it("does nothing on a refresh with nothing open", () => {
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.register("model", "model", body("options"));
    layer.refresh();
    expect(panels()).toEqual([]);
  });
});

describe("mountRevealLayer: closing gestures", () => {
  it("closes on a click outside the layer", () => {
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.open("model", "model", body("options"));
    document.body.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    expect(layer.current()).toBeNull();
  });

  it("stays open for a click inside the reveal", () => {
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.open("model", "model", body("options"));
    host
      .querySelector("[data-reveal]")
      ?.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    expect(layer.current()).toBe("model");
  });

  it("leaves a click on an anchor to that anchor's own toggle", () => {
    const button = anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.open("model", "model", body("options"));
    button.dispatchEvent(new MouseEvent("click", { bubbles: true }));
    expect(layer.current()).toBe("model");
  });

  it("closes on Escape", () => {
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.open("model", "model", body("options"));
    document.dispatchEvent(new KeyboardEvent("keydown", { key: "Escape" }));
    expect(layer.current()).toBeNull();
  });

  it("closes on Enter", () => {
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.open("model", "model", body("options"));
    document.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter" }));
    expect(layer.current()).toBeNull();
  });

  it("ignores a key that is not Escape", () => {
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.open("model", "model", body("options"));
    document.dispatchEvent(new KeyboardEvent("keydown", { key: "a" }));
    expect(layer.current()).toBe("model");
  });
});

describe("mountRevealLayer: dispose", () => {
  it("stops answering the document's gestures", () => {
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    const spy = vi.spyOn(document, "removeEventListener");
    layer.dispose();
    expect(spy).toHaveBeenCalledTimes(1);
    spy.mockRestore();
  });

  it("leaves the document's dismissal", () => {
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    const held = overlayDismissal(document).registered().length;
    layer.dispose();
    expect(overlayDismissal(document).registered().length).toBe(held - 1);
  });

  it("takes the layer out of the host", () => {
    anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.dispose();
    expect(host.querySelector(".topbar-reveal-layer")).toBeNull();
  });
});

describe("mountRevealLayer: the default DOM geometry", () => {
  // The layer's own reading of the page, used when no geometry is supplied —
  // the shape main.ts mounts. jsdom returns zeros from the real
  // getBoundingClientRect, so the rects are staged on the prototype and the
  // window's size is stubbed, and both are put back afterwards.
  const rects = new Map<Element, DOMRect>();
  let original: typeof Element.prototype.getBoundingClientRect;

  const rect = boxRect;

  beforeEach(() => {
    rects.clear();
    // Captured to be ASSIGNED back onto the prototype in afterEach, never called off the
    // reference, so there is no `this` to lose.
    // eslint-disable-next-line @typescript-eslint/unbound-method -- see above
    original = Element.prototype.getBoundingClientRect;
    Element.prototype.getBoundingClientRect = function staged(this: Element): DOMRect {
      return rects.get(this) ?? rect({ left: 0, top: 0, width: 0, height: 0 });
    };
    vi.stubGlobal("innerWidth", 1000);
    vi.stubGlobal("innerHeight", 800);
  });

  afterEach(() => {
    Element.prototype.getBoundingClientRect = original;
    vi.unstubAllGlobals();
  });

  /** Open a reveal under an anchor whose staged rect is ANCHORRECT. */
  function openWithStagedRects(anchorRect: DOMRect): HTMLElement {
    rects.set(host, rect({ left: 4, top: 2, width: 1000, height: 40 }));
    const button = anchor("model");
    rects.set(button, anchorRect);
    const layer = mountRevealLayer(host, pageFocusLeft());
    layer.open("model", "model", body("options"));
    const panel = host.querySelector<HTMLElement>("[data-reveal]")!;
    return panel;
  }

  it("places the panel under the anchor it read off the page, in the host's own box", () => {
    // ARRANGE / ACT
    const panel = openWithStagedRects(rect({ left: 120, top: 2, width: 90, height: 30 }));
    // ASSERT: anchor left 120 minus the host's left 4; top is the anchor's
    // bottom (32) minus the host's top (2).
    expect([panel.style.left, panel.style.top]).toEqual(["116px", "30px"]);
  });

  it("caps the panel's height at what the window it measured leaves below the strip", () => {
    // ARRANGE / ACT
    const panel = openWithStagedRects(rect({ left: 120, top: 2, width: 90, height: 30 }));
    // ASSERT: the stubbed 800px window, less the 32px top, less the 8px margin.
    expect(panel.style.maxHeight).toBe("760px");
  });
});

describe("mountRevealLayer: stacking", () => {
  /** The cascaded z-index of an element carrying ATTRS, mounted in the body. */
  function zIndexOf(attrs: { className?: string; component?: string }): number {
    const element = document.createElement("div");
    if (attrs.className !== undefined) element.className = attrs.className;
    if (attrs.component !== undefined) element.setAttribute("data-component", attrs.component);
    document.body.append(element);
    return Number(cascadedValue(element, "z-index"));
  }

  it.each([
    ["the news digest", { component: "news-digest" }],
    ["an open image", { component: "image-overlay" }],
  ])("stacks every topbar dropdown above %s, which covers only the feed", (_, overlay) => {
    const teardown = installStylesheet();
    try {
      expect(zIndexOf({ className: "topbar-reveal-layer" })).toBeGreaterThan(zIndexOf(overlay));
    } finally {
      teardown();
    }
  });

  it.each([
    ["the hover tooltip", { className: "app-tooltip" }],
    ["the login overlay", { component: "login-overlay" }],
  ])("stacks every topbar dropdown under %s", (_, above) => {
    const teardown = installStylesheet();
    try {
      expect(zIndexOf({ className: "topbar-reveal-layer" })).toBeLessThan(zIndexOf(above));
    } finally {
      teardown();
    }
  });
});

describe("mountRevealLayer: one element anchoring several reveals", () => {
  it("opens each reveal an element anchors, the second anchoring not displacing the first", () => {
    // Arrange: the summary was anchored for its hover popup and then for its
    // child menu (strip.ts), and the second mark overwrote the first.
    const summary = createControl();
    host.append(summary);
    asAnchor(summary, "description");
    asAnchor(summary, "children");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);

    // Act
    layer.open("description", "description", body("long summary"));
    const description = layer.current();
    layer.open("children", "children", body("children"));

    // Assert
    expect([description, layer.current()]).toEqual(["description", "children"]);
    layer.dispose();
  });
});

describe("mountRevealLayer: a hover reveal", () => {

  beforeEach(() => {
    vi.useFakeTimers();
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  /** A box anchoring the "description" hover reveal, and an unrelated spot outside it. */
  function hovered() {
    const box = anchor("description");
    const outside = anchor("model");
    const layer = mountRevealLayer(host, pageFocusLeft(), GEOMETRY);
    layer.hover(box, "description", "description", body("long summary"));
    const panel = (): HTMLElement | null => host.querySelector<HTMLElement>('[data-reveal="description"]');
    return { box, outside, layer, panel };
  }

  it("opens once the pointer has rested on its box for the delay", () => {
    const { box, layer } = hovered();
    pointer(box, "pointerenter");
    vi.advanceTimersByTime(HOVER_REVEAL_DELAY_MS);
    expect(panels()).toEqual(["description"]);
    layer.dispose();
  });

  it("opens nothing when the pointer leaves the box before the delay", () => {
    const { box, outside, layer } = hovered();
    pointer(box, "pointerenter");
    vi.advanceTimersByTime(HOVER_REVEAL_DELAY_MS - 1);
    pointer(box, "pointerleave", outside);
    vi.advanceTimersByTime(HOVER_REVEAL_DELAY_MS);
    expect(panels()).toEqual([]);
    layer.dispose();
  });

  it("closes when the pointer leaves the box for somewhere outside the reveal", () => {
    const { box, outside, layer } = hovered();
    pointer(box, "pointerenter");
    vi.advanceTimersByTime(HOVER_REVEAL_DELAY_MS);
    pointer(box, "pointerleave", outside);
    expect(panels()).toEqual([]);
    layer.dispose();
  });

  it("stays open while the pointer moves from the box into the reveal", () => {
    const { box, layer, panel } = hovered();
    pointer(box, "pointerenter");
    vi.advanceTimersByTime(HOVER_REVEAL_DELAY_MS);
    pointer(box, "pointerleave", panel()!.firstElementChild);
    expect(panels()).toEqual(["description"]);
    layer.dispose();
  });

  it("closes when the pointer leaves the reveal for somewhere outside the box", () => {
    const { box, outside, layer, panel } = hovered();
    pointer(box, "pointerenter");
    vi.advanceTimersByTime(HOVER_REVEAL_DELAY_MS);
    pointer(box, "pointerleave", panel());
    pointer(panel()!, "pointerleave", outside);
    expect(panels()).toEqual([]);
    layer.dispose();
  });

  it("stays open while the pointer moves from the reveal back onto the box", () => {
    const { box, layer, panel } = hovered();
    pointer(box, "pointerenter");
    vi.advanceTimersByTime(HOVER_REVEAL_DELAY_MS);
    pointer(panel()!, "pointerleave", box);
    pointer(box, "pointerenter", panel());
    vi.advanceTimersByTime(HOVER_REVEAL_DELAY_MS);
    expect(panels()).toEqual(["description"]);
    layer.dispose();
  });

  it("leaves a reveal the reader opened standing, neither replacing it nor closing it", () => {
    const { box, outside, layer } = hovered();
    layer.open("model", "model", body("options"));
    pointer(box, "pointerenter");
    vi.advanceTimersByTime(HOVER_REVEAL_DELAY_MS);
    pointer(box, "pointerleave", outside);
    expect(panels()).toEqual(["model"]);
    layer.dispose();
  });

  it("gives way to a reveal opened while its delay runs", () => {
    const { box, layer } = hovered();
    pointer(box, "pointerenter");
    layer.toggle("model", "model", body("options"));
    vi.advanceTimersByTime(HOVER_REVEAL_DELAY_MS);
    expect(panels()).toEqual(["model"]);
    layer.dispose();
  });

  it("opens nothing once disposed mid-delay", () => {
    const { box, layer } = hovered();
    pointer(box, "pointerenter");
    layer.dispose();
    vi.advanceTimersByTime(HOVER_REVEAL_DELAY_MS);
    expect(host.querySelector(".topbar-reveal")).toBeNull();
  });
});

describe("asAnchor", () => {
  it("joins a second name to the element's first rather than replacing it", () => {
    const element = createControl();
    asAnchor(element, "description");
    asAnchor(element, "children");
    expect(element.getAttribute("data-reveal-anchor")).toBe("description children");
  });

  it("names a reveal once however often it is marked", () => {
    const element = createControl();
    asAnchor(element, "session");
    asAnchor(element, "session");
    expect(element.getAttribute("data-reveal-anchor")).toBe("session");
  });
});
