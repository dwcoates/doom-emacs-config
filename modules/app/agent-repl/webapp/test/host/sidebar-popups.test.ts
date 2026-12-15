// @vitest-environment jsdom
// The sidebar's hover popups, drawn over the feed by the shown page. See
// src/host/sidebar-popups.ts.
import { overlayDismissal } from "../../src/overlay/dismiss.js";
import { afterEach, describe, expect, it, onTestFinished } from "vitest";

import {
  DISMISS_WHY,
  POPUP_LAYER_CLASS,
  createPopupMirror,
  elementAt,
  elementPath,
  installPopupLayer,
  pageAnchor,
  type PagePopupMessage,
  type PopupLayer,
  type PopupMirror,
  type SidebarPopupMessage,
} from "../../src/host/sidebar-popups.js";
import type { Rect } from "../../src/topbar/clamp.js";
import { REVEAL_MARGIN_PX } from "../../src/topbar/clamp.js";
import { captureLogRecords } from "../log-capture.js";
import { fakePopupTransport } from "./popup-transport.js";

/** A box of HEIGHT at the top-left, as a measured panel. */
function box(height: number, width = 200): Rect {
  return { left: 0, top: 0, right: width, bottom: height, width, height };
}

/**
 * Give every element a scrollTop that keeps what is set (jsdom's is always
 * zero), for the test it is called in; answers the restore.
 */
function keepScrollTops(): () => void {
  const original = Object.getOwnPropertyDescriptor(Element.prototype, "scrollTop");
  const kept = new WeakMap<Element, number>();
  Object.defineProperty(Element.prototype, "scrollTop", {
    configurable: true,
    get(this: Element) {
      return kept.get(this) ?? 0;
    },
    set(this: Element, value: number) {
      kept.set(this, value);
    },
  });
  return () => {
    if (original !== undefined) Object.defineProperty(Element.prototype, "scrollTop", original);
  };
}

/** A row's verb menu, shaped as the rail draws one (sidebar/verbs.ts): a plain verb, and a confirmation holding a typed field. */
const MENU =
  '<div class="sb-menu list-rows">' +
  '<div class="sb-menu-row"><button class="sb-menu-item" data-verb="open">Open</button></div>' +
  '<div class="sb-menu-row"><button class="sb-menu-item">Nuke…</button>' +
  '<div class="sb-confirm"><input type="text" class="sb-confirm-name"><button class="sb-confirm-go" data-verb="nuke">Nuke</button></div>' +
  "</div></div>";

const PANEL = '<div class="detail"><dl><dt>branch</dt><dd>main</dd></dl><div class="children"><ul><li>a</li></ul></div></div>';

let layer: PopupLayer | null = null;
let mirror: PopupMirror | null = null;

afterEach(() => {
  layer?.dispose();
  layer = null;
  mirror?.dispose();
  mirror = null;
  document.body.replaceChildren();
});

describe("elementPath and elementAt", () => {
  /** A ROOT holding two rows, the second holding a span with text. */
  function tree() {
    const root = document.createElement("div");
    root.innerHTML = "<p>one</p><p><b>x</b><span>two</span></p>";
    const span = root.querySelector("span")!;
    return { root, span };
  }

  it("names an element by its index among its parent's elements, from the root down", () => {
    const { root, span } = tree();
    expect(elementPath(root, span)).toEqual([1, 1]);
  });

  it("names a text node by the element holding it", () => {
    const { root, span } = tree();
    expect(elementPath(root, span.firstChild)).toEqual([1, 1]);
  });

  it("names the root itself by the empty path", () => {
    const { root } = tree();
    expect(elementPath(root, root)).toEqual([]);
  });

  it("names nothing outside the root", () => {
    const { root } = tree();
    expect(elementPath(root, document.createElement("i"))).toBeNull();
  });

  it("finds the element a path names", () => {
    const { root, span } = tree();
    expect(elementAt(root, [1, 1])).toBe(span);
  });

  it("finds nothing where the drawing holds no element", () => {
    const { root } = tree();
    expect(elementAt(root, [1, 4])).toBeNull();
  });

  it("finds in a copy of the markup the element its path named in the original", () => {
    const { root, span } = tree();
    const copy = document.createElement("div");
    copy.innerHTML = root.innerHTML;
    expect(elementAt(copy, elementPath(root, span)!)?.outerHTML).toBe(span.outerHTML);
  });
});

describe("pageAnchor", () => {
  it("stands the row's line at the page's own left edge", () => {
    expect(pageAnchor(40, 62)).toEqual({ left: 0, right: 0, top: 40, bottom: 62, width: 0, height: 22 });
  });
});

describe("the page's popup layer", () => {
  /** Install the layer over a fake transport, its panel measured at HEIGHT, with the offset told through OFFSET. */
  function install(height = 100) {
    const fake = fakePopupTransport<PagePopupMessage, SidebarPopupMessage>();
    sidebarKeys = 0;
    let tellOffset: ((pixels: number) => void) | null = null;
    layer = installPopupLayer({
      doc: document,
      win: window,
      transport: fake.transport,
      measure: () => box(height),
      onOffset: (listener) => {
        tellOffset = listener;
        return () => {
          tellOffset = null;
        };
      },
      sidebarDismissKey: () => {
        sidebarKeys += 1;
      },
    });
    const drawn = (): HTMLElement | null => document.querySelector<HTMLElement>(`.${POPUP_LAYER_CLASS} .detail`);
    return {
      ...fake,
      drawn,
      offset: (pixels: number) => tellOffset?.(pixels),
      sidebarKeys: () => sidebarKeys,
    };
  }
  let sidebarKeys = 0;

  describe("a dismiss key", () => {
    it.each(["Enter", "Escape"])("asks the sidebar to dismiss the panel for %s pressed in the page", (key) => {
      // ARRANGE
      const { deliver, posted } = install();
      deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
      // ACT
      document.body.dispatchEvent(new KeyboardEvent("keydown", { key, bubbles: true }));
      // ASSERT
      expect(posted).toEqual([{ kind: "dismiss", key: "ws-a", cause: "dismissKey" }]);
    });

    it("asks the sidebar to dismiss the panel for the page document's dismissal", () => {
      // ARRANGE
      const { deliver, posted } = install();
      deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
      // ACT
      const closed = overlayDismissal(document).dismiss("a dismiss key in workspace a's page");
      // ASSERT
      expect([closed, posted]).toEqual([["sidebar-popup"], [{ kind: "dismiss", key: "ws-a", cause: "dismissKey" }]]);
    });

    it("answers nothing closed with no panel drawn", () => {
      // ARRANGE
      const { posted } = install();
      // ACT
      const closed = overlayDismissal(document).dismiss("a dismiss key in workspace a's page");
      // ASSERT
      expect([closed, posted]).toEqual([[], []]);
    });

    it("tells the page of a dismiss key the sidebar relays", () => {
      // ARRANGE
      const { deliver, sidebarKeys: keys } = install();
      // ACT
      deliver({ kind: "dismissKey" });
      // ASSERT
      expect(keys()).toBe(1);
    });

    it("leaves the page document's dismissal once disposed", () => {
      // ARRANGE
      install();
      // ACT
      layer?.dispose();
      layer = null;
      // ASSERT
      expect(overlayDismissal(document).registered()).not.toContain("sidebar-popup");
    });
  });

  /** Press the pointer down on TARGET. */
  const press = (target: EventTarget): void => {
    target.dispatchEvent(new MouseEvent("pointerdown", { bubbles: true }));
  };

  describe("a press outside the panel", () => {
    it("asks the sidebar to dismiss the panel for a press in the page", () => {
      // ARRANGE
      const { deliver, posted } = install();
      deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
      // ACT
      press(document.body);
      // ASSERT
      expect(posted).toEqual([{ kind: "dismiss", key: "ws-a", cause: "press" }]);
    });

    it("asks nothing for a press on the panel itself", () => {
      // ARRANGE
      const { deliver, posted, drawn } = install();
      deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
      // ACT
      press(drawn()!.querySelector("dd")!);
      // ASSERT
      expect(posted).toEqual([]);
    });

    it("asks nothing for a press with no panel drawn", () => {
      // ARRANGE
      const { posted } = install();
      // ACT
      press(document.body);
      // ASSERT
      expect(posted).toEqual([]);
    });
  });

  it("lays its layer in the document, wearing the rail's id", () => {
    install();
    expect(document.querySelector(`#ws-sidebar.${POPUP_LAYER_CLASS}`)).not.toBeNull();
  });

  it("draws a shown panel inside an open row, so the rail's rules draw it", () => {
    const { deliver, drawn } = install();
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    expect(drawn()?.parentElement?.className).toBe("ws open");
  });

  it("places a shown panel at the page's left edge, meeting the sidebar with no gap, its top on the row's line", () => {
    const { deliver, drawn } = install();
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    expect([drawn()?.style.left, drawn()?.style.top]).toEqual(["0px", "40px"]);
  });

  it("slides a panel up to stand on the window's bottom edge for a row below it", () => {
    const { deliver, drawn } = install(100);
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: window.innerHeight + 50, bottom: window.innerHeight + 72 });
    expect(drawn()?.style.top).toBe(`${window.innerHeight - REVEAL_MARGIN_PX - 100}px`);
  });

  it("caps a panel taller than the window so it scrolls inside itself", () => {
    const { deliver, drawn } = install(window.innerHeight * 2);
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    expect(drawn()?.style.maxHeight).toBe(`${window.innerHeight - 2 * REVEAL_MARGIN_PX}px`);
  });

  it("places a panel at the row's height plus the sidebar's offset", () => {
    const { deliver, drawn, offset } = install();
    offset(12);
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    expect(drawn()?.style.top).toBe("52px");
  });

  it("places the panel on screen again when the offset changes", () => {
    const { deliver, drawn, offset } = install();
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    offset(-10);
    expect(drawn()?.style.top).toBe("30px");
  });

  it("keeps a scrolled panel where the reader scrolled it when the same panel is shown again", () => {
    onTestFinished(keepScrollTops());
    const { deliver, drawn } = install();
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    const list = drawn()?.querySelector("ul");
    if (list) list.scrollTop = 37;
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    expect(drawn()?.querySelector("ul")?.scrollTop).toBe(37);
  });

  it("draws another row's panel from its top, not where the last was scrolled", () => {
    onTestFinished(keepScrollTops());
    const { deliver, drawn } = install();
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    const list = drawn()?.querySelector("ul");
    if (list) list.scrollTop = 37;
    deliver({ kind: "show", revision: 1, key: "ws-b", html: PANEL, top: 40, bottom: 62 });
    expect(drawn()?.querySelector("ul")?.scrollTop).toBe(0);
  });

  describe("the details popup", () => {
    const WITH_DETAILS =
      '<div class="detail"><dl><dt>branch</dt><dd>main</dd></dl>' +
      '<div class="detail-more" tabindex="0"><span class="detail-more-label">details</span>' +
      '<div class="detail-sub"><div class="memory"><dl><dt>agent</dt><dd>98 MB</dd></dl></div></div></div></div>';
    const entry = (): HTMLElement | null => document.querySelector<HTMLElement>(`.${POPUP_LAYER_CLASS} .detail-more`);
    const sub = (): HTMLElement | null => document.querySelector<HTMLElement>(`.${POPUP_LAYER_CLASS} .detail-sub`);
    const hoverEntry = (): void => {
      entry()?.querySelector(".detail-more-label")?.dispatchEvent(new MouseEvent("mouseover", { bubbles: true }));
    };

    it("opens beside the copy, meeting its right edge with no gap", () => {
      // ARRANGE: every box measures 200 wide from the page's left edge.
      const { deliver } = install();
      deliver({ kind: "show", revision: 1, key: "ws-a", html: WITH_DETAILS, top: 40, bottom: 62 });
      // ACT
      hoverEntry();
      // ASSERT
      expect([entry()?.classList.contains("open"), sub()?.style.left]).toEqual([true, "200px"]);
    });

    it("stays open when the same panel is shown again", () => {
      // ARRANGE
      const { deliver } = install();
      deliver({ kind: "show", revision: 1, key: "ws-a", html: WITH_DETAILS, top: 40, bottom: 62 });
      hoverEntry();
      // ACT
      deliver({ kind: "show", revision: 1, key: "ws-a", html: WITH_DETAILS, top: 40, bottom: 62 });
      // ASSERT
      expect([entry()?.classList.contains("open"), sub()?.style.left]).toEqual([true, "200px"]);
    });

    it("is shut on another row's panel", () => {
      // ARRANGE
      const { deliver } = install();
      deliver({ kind: "show", revision: 1, key: "ws-a", html: WITH_DETAILS, top: 40, bottom: 62 });
      hoverEntry();
      // ACT
      deliver({ kind: "show", revision: 1, key: "ws-b", html: WITH_DETAILS, top: 80, bottom: 102 });
      // ASSERT
      expect(entry()?.classList.contains("open")).toBe(false);
    });

    it("is not reopened behind an entry the update hid", () => {
      // ARRANGE
      const { deliver } = install();
      deliver({ kind: "show", revision: 1, key: "ws-a", html: WITH_DETAILS, top: 40, bottom: 62 });
      hoverEntry();
      // ACT
      deliver({ kind: "show", revision: 1, key: "ws-a", html: WITH_DETAILS.replace('tabindex="0"', 'tabindex="0" hidden=""'), top: 40, bottom: 62 });
      // ASSERT
      expect(entry()?.classList.contains("open")).toBe(false);
    });
  });

  it("draws one panel at a time", () => {
    const { deliver } = install();
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    deliver({ kind: "show", revision: 1, key: "ws-b", html: PANEL, top: 80, bottom: 102 });
    expect([document.querySelectorAll(`.${POPUP_LAYER_CLASS} .detail`).length, layer?.shown()]).toEqual([1, "ws-b"]);
  });

  it("takes a hidden panel off", () => {
    const { deliver, drawn } = install();
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    deliver({ kind: "hide", key: "ws-a" });
    expect([drawn(), layer?.shown()]).toEqual([null, null]);
  });

  it("leaves the panel on screen when another row's panel is hidden", () => {
    const { deliver } = install();
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    deliver({ kind: "hide", key: "ws-b" });
    expect(layer?.shown()).toBe("ws-a");
  });

  it.each([
    ["enters", "mouseenter", true],
    ["leaves", "mouseleave", false],
  ] as const)("tells the sidebar when the pointer %s its panel", (_name, event, inside) => {
    const { deliver, drawn, posted } = install();
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    drawn()?.dispatchEvent(new MouseEvent(event));
    expect(posted).toEqual([{ kind: "pointer", key: "ws-a", inside }]);
  });

  describe("a row's verb menu", () => {
    /** The menu's copy drawn now, or null. */
    const menu = (): HTMLElement | null => document.querySelector<HTMLElement>(`.${POPUP_LAYER_CLASS} .sb-menu`);
    const field = (): HTMLInputElement => menu()!.querySelector<HTMLInputElement>("input")!;
    /** Type TEXT into the copy's field, as the reader does. */
    const type = (text: string): void => {
      field().value = text;
      field().dispatchEvent(new Event("input", { bubbles: true }));
    };

    it("is drawn inside an open row, as a panel is", () => {
      const { deliver } = install();
      deliver({ kind: "show", revision: 1, key: "row-menu:ws-a", html: MENU, top: 40, bottom: 62 });
      expect(menu()?.parentElement?.className).toBe("ws open");
    });

    it("stands where a row's panel stands: the page's left edge, its top on the row's line", () => {
      const { deliver } = install();
      deliver({ kind: "show", revision: 1, key: "row-menu:ws-a", html: MENU, top: 40, bottom: 62 });
      expect([menu()?.style.left, menu()?.style.top]).toEqual(["0px", "40px"]);
    });

    it("tells the sidebar which control a click on the copy landed on, under the copy's revision", () => {
      // ARRANGE
      const { deliver, posted } = install();
      deliver({ kind: "show", revision: 4, key: "row-menu:ws-a", html: MENU, top: 40, bottom: 62 });
      // ACT
      menu()!.querySelector<HTMLElement>('[data-verb="open"]')!.click();
      // ASSERT
      expect(posted).toEqual([{ kind: "click", key: "row-menu:ws-a", revision: 4, path: [0, 0] }]);
    });

    it("tells the sidebar nothing for a click outside the copy", () => {
      // ARRANGE
      const { deliver, posted } = install();
      deliver({ kind: "show", revision: 1, key: "row-menu:ws-a", html: MENU, top: 40, bottom: 62 });
      // ACT
      document.body.click();
      // ASSERT
      expect(posted).toEqual([]);
    });

    it("tells the sidebar what a field of the copy now holds", () => {
      // ARRANGE
      const { deliver, posted } = install();
      deliver({ kind: "show", revision: 2, key: "row-menu:ws-a", html: MENU, top: 40, bottom: 62 });
      // ACT
      type("one");
      // ASSERT
      expect(posted).toEqual([{ kind: "input", key: "row-menu:ws-a", revision: 2, path: [1, 1, 0], value: "one" }]);
    });

    it("keeps what the reader typed, the focus and the caret when the same menu is drawn again", () => {
      // ARRANGE
      const { deliver } = install();
      deliver({ kind: "show", revision: 1, key: "row-menu:ws-a", html: MENU, top: 40, bottom: 62 });
      type("one");
      field().focus();
      field().setSelectionRange(1, 2);
      // ACT
      deliver({ kind: "show", revision: 2, key: "row-menu:ws-a", html: MENU.replace('class="sb-confirm-go"', 'class="sb-confirm-go armed"'), top: 40, bottom: 62 });
      // ASSERT
      expect([field().value, document.activeElement === field(), field().selectionStart, field().selectionEnd]).toEqual(["one", true, 1, 2]);
    });

    it("tells the sidebar the kept text again under the new revision", () => {
      // ARRANGE
      const { deliver, posted } = install();
      deliver({ kind: "show", revision: 1, key: "row-menu:ws-a", html: MENU, top: 40, bottom: 62 });
      type("one");
      posted.length = 0;
      // ACT
      deliver({ kind: "show", revision: 2, key: "row-menu:ws-a", html: MENU, top: 40, bottom: 62 });
      // ASSERT
      expect(posted).toEqual([{ kind: "input", key: "row-menu:ws-a", revision: 2, path: [1, 1, 0], value: "one" }]);
    });

    it("keeps no text typed into another row's menu", () => {
      // ARRANGE
      const { deliver } = install();
      deliver({ kind: "show", revision: 1, key: "row-menu:ws-a", html: MENU, top: 40, bottom: 62 });
      type("one");
      // ACT
      deliver({ kind: "show", revision: 2, key: "row-menu:ws-b", html: MENU, top: 80, bottom: 102 });
      // ASSERT
      expect(field().value).toBe("");
    });
  });

  describe("the page losing the focus", () => {
    it("asks the sidebar to dismiss the panel drawn", () => {
      // ARRANGE
      const { deliver, posted } = install();
      deliver({ kind: "show", revision: 1, key: "row-menu:ws-a", html: MENU, top: 40, bottom: 62 });
      // ACT
      window.dispatchEvent(new Event("blur"));
      // ASSERT
      expect(posted).toEqual([{ kind: "dismiss", key: "row-menu:ws-a", cause: "blur" }]);
    });

    it("asks nothing with no panel drawn", () => {
      const { posted } = install();
      window.dispatchEvent(new Event("blur"));
      expect(posted).toEqual([]);
    });
  });

  it("records a shown popup with no panel in it at error, and draws nothing", () => {
    const capture = captureLogRecords();
    const { deliver, drawn } = install();
    deliver({ kind: "show", revision: 1, key: "ws-a", html: "<p>no panel</p>", top: 40, bottom: 62 });
    capture.logger.flush();
    const record = capture.sent.find((r) => r.operation === "page.sidebar-popup.no-panel");
    expect([record?.level.case, drawn(), layer?.shown()]).toEqual(["error", null, null]);
  });

  it("stops listening, closes its transport and removes its layer when disposed", () => {
    const { listeners, closed } = install();
    layer?.dispose();
    layer = null;
    expect([listeners.size, closed(), document.querySelector(`.${POPUP_LAYER_CLASS}`)]).toEqual([0, true, null]);
  });

  it("stops hearing presses when disposed", () => {
    // ARRANGE
    const { posted } = install();
    // ACT
    layer?.dispose();
    layer = null;
    press(document.body);
    // ASSERT
    expect(posted).toEqual([]);
  });

  it("stops hearing its window's blur when disposed", () => {
    // ARRANGE
    const { deliver, posted } = install();
    deliver({ kind: "show", revision: 1, key: "ws-a", html: PANEL, top: 40, bottom: 62 });
    // ACT
    layer?.dispose();
    layer = null;
    window.dispatchEvent(new Event("blur"));
    // ASSERT
    expect(posted).toEqual([]);
  });
});

describe("the sidebar's popup mirror", () => {
  /** A row line at TOP to TOP+22 and its panel, in the document; the mirror's watch is triggered by hand. */
  function setUp(top = 40, focused = false) {
    const fake = fakePopupTransport<SidebarPopupMessage, PagePopupMessage>();
    const line = document.createElement("div");
    line.getBoundingClientRect = () => DOMRect.fromRect({ x: 0, y: top, width: 300, height: 22 });
    const detail = document.createElement("div");
    detail.className = "detail";
    detail.textContent = "branch main";
    document.body.append(line, detail);
    const watched = { fire: null as (() => void) | null, stopped: 0 };
    mirror = createPopupMirror({
      transport: fake.transport,
      hasFocus: () => focused,
      watch: (_el, fn) => {
        watched.fire = fn;
        return () => {
          watched.stopped += 1;
        };
      },
    });
    return { ...fake, line, detail, watched };
  }

  it("tells the page of a dismiss key pressed in the sidebar", () => {
    const { posted } = setUp();
    mirror?.dismissKey();
    expect(posted).toEqual([{ kind: "dismissKey" }]);
  });

  it("hands the page the panel's markup and its row line's span", () => {
    const { posted, line, detail } = setUp(40);
    mirror?.show("ws-a", detail, line);
    expect(posted).toEqual([{ kind: "show", revision: 1, key: "ws-a", html: detail.outerHTML, top: 40, bottom: 62 }]);
  });

  it("hands the page the panel again whenever it changes", () => {
    const { posted, line, detail, watched } = setUp();
    mirror?.show("ws-a", detail, line);
    detail.textContent = "branch other";
    watched.fire?.();
    expect((posted[1] as { html: string }).html).toContain("branch other");
  });

  it("hands the page the panel's new place when its line moves", () => {
    const { posted, line, detail } = setUp(40);
    mirror?.show("ws-a", detail, line);
    line.getBoundingClientRect = () => DOMRect.fromRect({ x: 0, y: 90, width: 300, height: 22 });
    mirror?.place("ws-a");
    expect((posted[1] as { top: number }).top).toBe(90);
  });

  it("tells the page the panel closed, and stops watching it", () => {
    const { posted, line, detail, watched } = setUp();
    mirror?.show("ws-a", detail, line);
    mirror?.hide("ws-a");
    expect([posted.at(-1), watched.stopped]).toEqual([{ kind: "hide", key: "ws-a" }, 1]);
  });

  it("closes the last panel when another row's opens", () => {
    const { posted, line, detail } = setUp();
    mirror?.show("ws-a", detail, line);
    mirror?.show("ws-b", detail, line);
    expect(posted.map((m) => (m as { kind: string; key: string }).kind + ":" + (m as { key: string }).key)).toEqual([
      "show:ws-a",
      "hide:ws-a",
      "show:ws-b",
    ]);
  });

  it("ignores a hide of a panel that is not the one open", () => {
    const { posted, line, detail } = setUp();
    mirror?.show("ws-a", detail, line);
    mirror?.hide("ws-b");
    expect(posted).toHaveLength(1);
  });

  it.each([
    ["enters", true, "mouseenter"],
    ["leaves", false, "mouseleave"],
  ] as const)("replays the pointer that %s the page's copy on its own panel", (_name, inside, event) => {
    const { deliver, line, detail } = setUp();
    const seen: string[] = [];
    detail.addEventListener(event, () => seen.push(event));
    mirror?.show("ws-a", detail, line);
    deliver({ kind: "pointer", key: "ws-a", inside });
    expect(seen).toEqual([event]);
  });

  it("tells its listeners why the page dismissed the open panel", () => {
    // ARRANGE
    const { deliver, line, detail } = setUp();
    const whys: string[] = [];
    mirror?.onDismissed((why) => whys.push(why));
    mirror?.show("ws-a", detail, line);
    // ACT
    deliver({ kind: "dismiss", key: "ws-a", cause: "press" });
    // ASSERT
    expect(whys).toEqual([DISMISS_WHY.press]);
  });

  it.each([
    ["another panel's", "ws-b", true],
    ["a closed panel's", "ws-a", false],
  ] as const)("tells nothing for %s dismiss", (_name, key, opened) => {
    // ARRANGE
    const { deliver, line, detail } = setUp();
    const whys: string[] = [];
    mirror?.onDismissed((why) => whys.push(why));
    if (opened) mirror?.show("ws-a", detail, line);
    // ACT
    deliver({ kind: "dismiss", key, cause: "press" });
    // ASSERT
    expect(whys).toEqual([]);
  });

  it("tells nothing once the listener stopped", () => {
    // ARRANGE
    const { deliver, line, detail } = setUp();
    const whys: string[] = [];
    const stop = mirror!.onDismissed((why) => whys.push(why));
    mirror?.show("ws-a", detail, line);
    // ACT
    stop();
    deliver({ kind: "dismiss", key: "ws-a", cause: "press" });
    // ASSERT
    expect(whys).toEqual([]);
  });

  it("names each panel it hands over by a revision one past the last", () => {
    const { posted, line, detail, watched } = setUp();
    mirror?.show("ws-a", detail, line);
    watched.fire?.();
    mirror?.show("ws-b", detail, line);
    expect(posted.filter((m) => (m as { kind: string }).kind === "show").map((m) => (m as { revision: number }).revision)).toEqual([1, 2, 3]);
  });

  describe("a gesture on the page's copy", () => {
    /** The rail's own verb menu, mirrored as ws-a's. */
    function menuUp(focused = false) {
      const up = setUp(40, focused);
      const menu = document.createElement("div");
      menu.innerHTML = MENU;
      const panel = menu.firstElementChild as HTMLElement;
      document.body.append(panel);
      mirror?.show("row-menu:ws-a", panel, up.line);
      return { ...up, panel };
    }

    it("clicks the panel's own control the click on the copy landed on", () => {
      // ARRANGE
      const { deliver, panel } = menuUp();
      const clicked: string[] = [];
      panel.querySelector('[data-verb="open"]')!.addEventListener("click", () => clicked.push("open"));
      // ACT
      deliver({ kind: "click", key: "row-menu:ws-a", revision: 1, path: [0, 0] });
      // ASSERT
      expect(clicked).toEqual(["open"]);
    });

    it("puts the copy's text into the panel's own field, as typing there would", () => {
      // ARRANGE
      const { deliver, panel } = menuUp();
      const heard: string[] = [];
      const input = panel.querySelector("input")!;
      input.addEventListener("input", () => heard.push(input.value));
      // ACT
      deliver({ kind: "input", key: "row-menu:ws-a", revision: 1, path: [1, 1, 0], value: "one" });
      // ASSERT
      expect(heard).toEqual(["one"]);
    });

    it("drops a gesture on a copy the panel has since been redrawn past", () => {
      // ARRANGE
      const { deliver, panel, watched } = menuUp();
      const clicked: string[] = [];
      panel.querySelector('[data-verb="open"]')!.addEventListener("click", () => clicked.push("open"));
      watched.fire?.();
      // ACT
      deliver({ kind: "click", key: "row-menu:ws-a", revision: 1, path: [0, 0] });
      // ASSERT
      expect(clicked).toEqual([]);
    });

    it("records the dropped gesture at info", () => {
      // ARRANGE
      const capture = captureLogRecords();
      const { deliver, watched } = menuUp();
      watched.fire?.();
      // ACT
      deliver({ kind: "click", key: "row-menu:ws-a", revision: 1, path: [0, 0] });
      capture.logger.flush();
      // ASSERT
      const record = capture.sent.find((r) => r.operation === "sidebar.popup-mirror.stale-gesture");
      expect(record?.level.case).toBe("info");
    });

    it("refuses a gesture naming no element the panel holds, and records it at error", () => {
      // ARRANGE
      const capture = captureLogRecords();
      const { deliver } = menuUp();
      // ACT
      const act = (): void => deliver({ kind: "click", key: "row-menu:ws-a", revision: 1, path: [9] });
      // ASSERT
      expect(act).toThrow(/names no such element/);
      capture.logger.flush();
      const record = capture.sent.find((r) => r.operation === "sidebar.popup-mirror.gesture-unresolved");
      expect(record?.level.case).toBe("error");
    });

    it("refuses typing that names an element no field is", () => {
      const { deliver } = menuUp();
      expect(() => deliver({ kind: "input", key: "row-menu:ws-a", revision: 1, path: [0, 0], value: "one" })).toThrow(/names no such element/);
    });
  });

  describe("the page losing the focus", () => {
    it("tells its listeners when the rail does not hold the focus", () => {
      // ARRANGE
      const { deliver, line, detail } = setUp(40, false);
      const whys: string[] = [];
      mirror?.onDismissed((why) => whys.push(why));
      mirror?.show("ws-a", detail, line);
      // ACT
      deliver({ kind: "dismiss", key: "ws-a", cause: "blur" });
      // ASSERT
      expect(whys).toEqual([DISMISS_WHY.blur]);
    });

    it("tells nothing when the rail took the focus back, the rail judging the press", () => {
      // ARRANGE
      const { deliver, line, detail } = setUp(40, true);
      const whys: string[] = [];
      mirror?.onDismissed((why) => whys.push(why));
      mirror?.show("ws-a", detail, line);
      // ACT
      deliver({ kind: "dismiss", key: "ws-a", cause: "blur" });
      // ASSERT
      expect(whys).toEqual([]);
    });

    it("still tells a press elsewhere when the rail holds the focus", () => {
      // ARRANGE
      const { deliver, line, detail } = setUp(40, true);
      const whys: string[] = [];
      mirror?.onDismissed((why) => whys.push(why));
      mirror?.show("ws-a", detail, line);
      // ACT
      deliver({ kind: "dismiss", key: "ws-a", cause: "press" });
      // ASSERT
      expect(whys).toEqual([DISMISS_WHY.press]);
    });
  });

  describe("where the pointer is", () => {
    it("is off the copy before the page says otherwise", () => {
      const { line, detail } = setUp();
      mirror?.show("ws-a", detail, line);
      expect(mirror?.pointerOnCopy()).toBe(false);
    });

    it.each([
      ["on the copy once the page says it entered", [true], true],
      ["off the copy once the page says it left", [true, false], false],
    ] as const)("is %s", (_name, insides, expected) => {
      const { deliver, line, detail } = setUp();
      mirror?.show("ws-a", detail, line);
      for (const inside of insides) deliver({ kind: "pointer", key: "ws-a", inside });
      expect(mirror?.pointerOnCopy()).toBe(expected);
    });

    it("is off the copy of a panel opened since", () => {
      const { deliver, line, detail } = setUp();
      mirror?.show("ws-a", detail, line);
      deliver({ kind: "pointer", key: "ws-a", inside: true });
      mirror?.show("ws-b", detail, line);
      expect(mirror?.pointerOnCopy()).toBe(false);
    });
  });

  it("replays nothing for another row's panel", () => {
    const { deliver, line, detail } = setUp();
    const seen: string[] = [];
    detail.addEventListener("mouseenter", () => seen.push("enter"));
    mirror?.show("ws-a", detail, line);
    deliver({ kind: "pointer", key: "ws-b", inside: true });
    expect(seen).toEqual([]);
  });
});
