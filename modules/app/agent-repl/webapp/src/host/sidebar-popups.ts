/**
 * sidebar-popups — THE SIDEBAR'S HOVER POPUPS ARE DRAWN OVER THE FEED (owner
 * request, 2026-10-31), BY THE SHOWN WORKSPACE'S PAGE (owner ruling,
 * 2026-12-14).
 *
 * A row's detail panel opens to the right of the sidebar, over the feed, its
 * top on the row's own line. The sidebar is a web view of its own
 * (host/sidebar-page.ts), which cannot draw past its window's edge, so the
 * shown page, the web view in the window right of it, draws the panel: the
 * sidebar keeps its own panel hidden and hands the page a copy of it, and the
 * row's place.
 *
 * THROUGH THE DAEMON, NEVER EMACS. Each workspace page is a web view of its
 * own, at its own origin, in a web content process of its own, so nothing
 * on the page reaches the sidebar directly. The sidebar posts `show` with the
 * panel's markup and the row line's top and bottom, and `hide` when it
 * closes, to the daemon (sidebar-popup-relay.ts, RelaySidebarPopup), which
 * pushes them to the shown workspace's page; the page answers `pointer` as the
 * pointer enters and leaves its copy (ReplyToSidebarPopup), which the sidebar
 * replays on its own hidden panel as `mouseenter`/`mouseleave`, so the row's
 * one hover owner (sidebar/row-hover.ts) keeps the panel open while the
 * pointer is on it.
 *
 * WHERE IT LANDS. A row's height in the sidebar is its height in the page
 * plus how far below the page's top the sidebar's window starts, which Emacs
 * measures from both windows and tells the page (host/sidebar-offset.ts;
 * zero while both run from the frame's top). The page places the copy with
 * `clampBeside` against an anchor at its own left edge: its top on the row's
 * line, sliding up only as far as the feed window's bottom edge demands, and
 * scrolling inside itself past that. A row beside the composer, below the
 * feed's window, gets its panel standing on the feed's bottom edge.
 *
 * THE PANEL MEETS THE SIDEBAR. The page's web view starts at the seam with
 * the sidebar's (Emacs measures the two windows a one-pixel divider apart), so
 * the anchor's right edge is the page's left edge and the panel's left edge is
 * zero (`besideFloor`): no margin stands between a panel and its row.
 *
 * A PRESS ANYWHERE BUT ON THE PANEL CLOSES IT (owner request, 2026-11-02),
 * as a click away from it in the rail does: a press in the page outside the
 * layer answers `dismiss` (cause `press`), and the sidebar lets go of every
 * popup the way it does when the user leaves the rail (sidebar/transients.ts),
 * which hides the copy.
 *
 * A PRESS ON THE COPY IS A PRESS ON THE PANEL (owner request, 2026-11-06:
 * the row's "⋯" verb menu is drawn here, as its hover panel is). The page
 * replays every `click` and `input` on its copy to the sidebar (`click`,
 * `input`), which replays it on its own hidden panel, so the panel's controls
 * run from the one place that holds their requests and draws their answers;
 * the answer changes the panel, which the sidebar posts again. Each `show`
 * carries a revision and each gesture the revision of the copy it landed on,
 * so a gesture on a copy the sidebar has since redrawn is dropped rather than
 * landing on whatever control now holds its place. The text the reader typed
 * into the copy is the page's: a redraw puts it back, and posts it again
 * under the new revision, so the sidebar's panel holds what the copy shows.
 *
 * THE FOCUS THE PRESS TOOK. A press on the copy hands the page's web view the
 * focus, which the sidebar sees as its own `blur`; it lets go of nothing for
 * it while the page says the pointer is on the copy (`pointer`). The page
 * says so as the pointer arrives, ahead of any press there, but the notice
 * and the `blur` reach the sidebar by different paths, so it is the pointer's
 * own travel that orders them, not the relay (org/todo.md). Once the page
 * holds the focus, its own `blur` answers `dismiss` (cause `blur`), which the
 * sidebar heeds only while it has not taken the focus back itself: a press
 * back in the rail is the rail's to judge (`dropdowns.ts`).
 *
 * A DISMISS KEY ANYWHERE CLOSES IT (owner request, 2026-11-27): the layer is
 * an overlay of the page's document (overlay/dismiss.ts), so Enter or Escape
 * pressed in the page answers `dismiss` (cause `dismissKey`). A dismiss key
 * pressed in the sidebar is relayed here (`dismissKey`), and the page closes
 * every overlay over its feed, which the sidebar cannot reach.
 *
 * The markup is the sidebar's own drawing of the panel, from the same bundle,
 * and is drawn into the page verbatim: nothing in it comes from outside the
 * webapp's own DOM.
 */
import { pageMutationObserver, queryAll } from "../dom.js";
import { createListeners } from "../listeners.js";
import { createLogger } from "../log.js";
import { closeWhileOpen, overlayDismissal } from "../overlay/dismiss.js";
import { scrollKept } from "../scroll.js";
import type { Rect } from "../topbar/clamp.js";
import { placeBeside, viewportOf } from "../placement.js";
import { detailsEntry, placeDetailsPanel, wireDetailsEntry } from "../sidebar/detail-more.js";

const log = createLogger("webapp.host.sidebar-popups");

/** The id the page's popup layer wears: the rail's own, so one stylesheet draws a panel in either. */
export const POPUP_LAYER_ID = "ws-sidebar";

/**
 * What the rail hands the host as a popup: a detail panel (a row's, the
 * version's memory popup) or a row's verb menu. Markup holding neither is no
 * popup.
 */
export const POPUP_PANEL_SELECTOR = ".detail, .sb-menu";

/** The class the page's popup layer wears beside the rail's id. */
export const POPUP_LAYER_CLASS = "sidebar-popups";

/** sidebar -> page: show the panel KEY at REVISION, drawn as HTML, beside the row line spanning TOP to BOTTOM. */
export interface ShowPopupMessage {
  readonly kind: "show";
  readonly key: string;
  readonly revision: number;
  readonly html: string;
  readonly top: number;
  readonly bottom: number;
}

/** sidebar -> page: the panel KEY closed. */
export interface HidePopupMessage {
  readonly kind: "hide";
  readonly key: string;
}

/** page -> sidebar: the pointer entered (INSIDE) or left the page's copy of panel KEY. */
export interface PopupPointerMessage {
  readonly kind: "pointer";
  readonly key: string;
  readonly inside: boolean;
}

/** page -> sidebar: the reader clicked the element at PATH in the page's copy of panel KEY at REVISION. */
export interface PopupClickMessage {
  readonly kind: "click";
  readonly key: string;
  readonly revision: number;
  readonly path: readonly number[];
}

/** page -> sidebar: the text field at PATH in the page's copy of panel KEY at REVISION now holds VALUE. */
export interface PopupInputMessage {
  readonly kind: "input";
  readonly key: string;
  readonly revision: number;
  readonly path: readonly number[];
  readonly value: string;
}

/**
 * Why the page let go of its copy (agentrepl.v1 SidebarPopupDismiss.cause): a
 * press in the page outside the copy, the page's web view losing the focus a
 * press on the copy gave it, or a dismiss key pressed in the page.
 */
export type PopupDismissCause = "press" | "blur" | "dismissKey";

/** What each dismissal cause is told to the sidebar's listeners as. */
export const DISMISS_WHY: Readonly<Record<PopupDismissCause, string>> = {
  press: "a press in the workspace page outside the popup",
  blur: "the workspace page lost the focus",
  dismissKey: "a dismiss key pressed in the workspace page",
};

/** The cause every page overlay is dismissed for when the sidebar relays a dismiss key. */
export const SIDEBAR_DISMISS_KEY_CAUSE = "a dismiss key pressed in the sidebar";

/** page -> sidebar: the page let go of its copy of panel KEY, for CAUSE. */
export interface DismissPopupMessage {
  readonly kind: "dismiss";
  readonly key: string;
  readonly cause: PopupDismissCause;
}

/** sidebar -> page: the reader pressed a dismiss key in the sidebar (overlay/dismiss.ts). */
export interface DismissKeyPopupMessage {
  readonly kind: "dismissKey";
}

export type SidebarPopupMessage = ShowPopupMessage | HidePopupMessage | DismissKeyPopupMessage;

/** Every message the page sends the sidebar. */
export type PagePopupMessage = PopupPointerMessage | PopupClickMessage | PopupInputMessage | DismissPopupMessage;

/**
 * One side's end of the relay (sidebar-popup-relay.ts): what it posts, and
 * what it hears, each a message of this module's vocabulary.
 */
export interface PopupTransport<Out, In> {
  post(message: Out): void;
  /** Tell LISTENER every message that arrives; answers the stop. */
  onMessage(listener: (message: In) => void): () => void;
  close(): void;
}

/**
 * Where NODE stands under ROOT: the index of each element, among its parent's
 * element children, on the way down from ROOT; null when NODE is not under
 * ROOT. The copy is the panel's markup verbatim, so a path read in one names
 * the same element in the other.
 */
export function elementPath(root: Element, node: Node | null): number[] | null {
  const path: number[] = [];
  let at: Node | null = node instanceof Element ? node : (node?.parentElement ?? null);
  while (at !== null && at !== root) {
    const parent: Element | null = at.parentElement;
    if (parent === null) return null;
    path.unshift(Array.prototype.indexOf.call(parent.children, at));
    at = parent;
  }
  return at === root ? path : null;
}

/** The element PATH names under ROOT (`elementPath`), or null when the drawing holds none there. */
export function elementAt(root: Element, path: readonly number[]): Element | null {
  let at: Element | null = root;
  for (const index of path) {
    at = at.children.item(index);
    if (at === null) return null;
  }
  return at;
}

/** The anchor a panel is placed beside in the page: the row's line, at the page's own left edge. */
export function pageAnchor(top: number, bottom: number): Rect {
  return { left: 0, right: 0, top, bottom, width: 0, height: Math.max(0, bottom - top) };
}

// ---------------------------------------------------------------------------
// The page's side: the layer the copies are drawn in.
// ---------------------------------------------------------------------------

/** The page's popup layer. */
export interface PopupLayer {
  /** The key of the panel drawn now, or null. */
  shown(): string | null;
  dispose(): void;
}

/** What the layer needs from its environment, injectable for tests. */
export interface PopupLayerEnv {
  readonly doc: Document;
  readonly win: Window;
  readonly transport: PopupTransport<PagePopupMessage, SidebarPopupMessage>;
  /** An element's laid-out box; `getBoundingClientRect` when omitted. */
  readonly measure?: (el: Element) => Rect;
  /**
   * Subscribe to how far below the page's top the sidebar's window starts
   * (host/sidebar-offset.ts, which Emacs measures); answers the stop. Zero, the
   * two windows' tops level, when omitted.
   */
  readonly onOffset?: (listener: (pixels: number) => void) => () => void;
  /** Told every dismiss key the sidebar relays (`dismissKey`). Nothing is told when omitted. */
  readonly sidebarDismissKey?: () => void;
}

/** Draw the sidebar's popups over the page, from what TRANSPORT carries. */
export function installPopupLayer(env: PopupLayerEnv): PopupLayer {
  const { doc, win, transport } = env;
  const measure = env.measure ?? ((el: Element) => el.getBoundingClientRect());
  const layer = doc.createElement("nav");
  layer.id = POPUP_LAYER_ID;
  layer.className = POPUP_LAYER_CLASS;
  doc.body.appendChild(layer);
  let key: string | null = null;
  /** The last panel shown, so a changed offset places it again. */
  let last: ShowPopupMessage | null = null;
  let offset = 0;

  /** The panel drawn now, whichever of the rail's popups it is. */
  const panel = (): HTMLElement | null => layer.querySelector<HTMLElement>(`:scope > .ws > :is(${POPUP_PANEL_SELECTOR})`);
  const point = (inside: boolean) => (): void => {
    if (key === null) return;
    const message: PopupPointerMessage = { kind: "pointer", key, inside };
    transport.post(message);
  };
  const entered = point(true);
  const left = point(false);

  /** Ask the sidebar to let go of the panel drawn now, for CAUSE; nothing when none is. */
  const dismiss = (cause: PopupDismissCause): void => {
    if (key === null) return;
    const message: DismissPopupMessage = { kind: "dismiss", key, cause };
    transport.post(message);
  };
  const onPointerDown = (event: Event): void => {
    if (event.target instanceof Node && layer.contains(event.target)) return;
    dismiss("press");
  };
  const onBlur = (): void => {
    dismiss("blur");
  };

  /** The revision of the copy drawn now. */
  let revision = 0;
  /** Post a click on the copy to the sidebar; nothing for a click outside it. */
  const onClick = (event: Event): void => {
    const drawn = panel();
    const path = drawn === null || key === null ? null : elementPath(drawn, event.target as Node | null);
    if (path === null || key === null) return;
    const message: PopupClickMessage = { kind: "click", key, revision, path };
    transport.post(message);
  };
  const postInput = (field: HTMLInputElement | HTMLTextAreaElement): void => {
    const drawn = panel();
    const path = drawn === null ? null : elementPath(drawn, field);
    if (path === null || key === null) return;
    const message: PopupInputMessage = { kind: "input", key, revision, path, value: field.value };
    transport.post(message);
  };
  const onInput = (event: Event): void => {
    const field = event.target;
    if (field instanceof HTMLInputElement || field instanceof HTMLTextAreaElement) postInput(field);
  };

  /** Every text field in the copy, in drawn order. */
  const fields = (): Array<HTMLInputElement | HTMLTextAreaElement> => {
    const drawn = panel();
    return drawn === null ? [] : queryAll<HTMLInputElement | HTMLTextAreaElement>(drawn, "input, textarea");
  };
  /** What the reader typed into the copy, and where the caret stood. */
  interface KeptField {
    readonly value: string;
    readonly focused: boolean;
    readonly start: number | null;
    readonly end: number | null;
  }
  const keepFields = (): KeptField[] =>
    fields().map((field) => ({
      value: field.value,
      focused: doc.activeElement === field,
      start: field.selectionStart,
      end: field.selectionEnd,
    }));
  const restoreFields = (kept: readonly KeptField[]): void => {
    fields().forEach((field, i) => {
      const was = kept[i];
      if (was === undefined) return;
      if (was.value !== "" && field.value !== was.value) {
        field.value = was.value;
        // THE SIDEBAR'S PANEL HOLDS WHAT THE COPY SHOWS, under the revision
        // just drawn: a keystroke posted under the last one may have been
        // dropped as stale.
        postInput(field);
      }
      if (was.focused) {
        field.focus();
        if (was.start !== null && was.end !== null) field.setSelectionRange(was.start, was.end);
      }
    });
  };

  /** The scroll offsets of the panel and every scroller in it, in drawn order. */
  const scrollTops = (): number[] => {
    const drawn = panel();
    return drawn === null ? [] : [drawn, ...queryAll<HTMLElement>(drawn, "*")].map((el) => el.scrollTop);
  };
  const restoreScrollTops = (tops: readonly number[]): void => {
    const drawn = panel();
    if (drawn === null) return;
    [drawn, ...queryAll<HTMLElement>(drawn, "*")].forEach((el, i) => {
      const top = tops[i];
      if (top !== undefined && top > 0) scrollKept(el, top);
    });
  };

  const clear = (): void => {
    const drawn = panel();
    drawn?.removeEventListener("mouseenter", entered);
    drawn?.removeEventListener("mouseleave", left);
    layer.replaceChildren();
    key = null;
  };

  const show = (message: ShowPopupMessage): void => {
    const wasKey = key;
    // AN UPDATE OF THE PANEL ON SCREEN KEEPS WHERE THE READER SCROLLED IT: the
    // memory block refreshes while the panel is open, and a redraw that reset
    // a scrolled children list would snatch it back to the top.
    const scrolls = wasKey === message.key ? scrollTops() : null;
    const kept = wasKey === message.key ? keepFields() : null;
    // ITS DETAILS POPUP STAYS OPEN ACROSS AN UPDATE TOO (sidebar/detail-more.ts):
    // the copy opens it here, the sidebar's own panel never does, so every
    // redraw would otherwise shut it under the pointer.
    const drawnBefore = panel();
    const detailsOpen =
      wasKey === message.key && drawnBefore !== null && detailsEntry(drawnBefore)?.classList.contains("open") === true;
    clear();
    // THE ROW'S OWN CLASSES around the copy, so the stylesheet's rules for an
    // open row's panel (`#ws-sidebar .ws.open > .detail`) draw it here too.
    const row = doc.createElement("div");
    row.className = "ws open";
    row.innerHTML = message.html;
    layer.appendChild(row);
    const drawn = panel();
    if (drawn === null) {
      log.error("the sidebar handed the page a popup with no panel in it", {
        operation: "page.sidebar-popup.no-panel",
        context: { key: message.key },
      });
      layer.replaceChildren();
      return;
    }
    key = message.key;
    revision = message.revision;
    last = message;
    // THE ROW'S HEIGHT IN THE PAGE is its height in the sidebar plus how far
    // below the page's top the sidebar's window starts, which Emacs measures.
    const placement = placeBeside(drawn, pageAnchor(message.top + offset, message.bottom + offset), viewportOf(win), measure);
    drawn.addEventListener("mouseenter", entered);
    drawn.addEventListener("mouseleave", left);
    // THE DETAILS POPUP STANDS BESIDE THIS COPY as the copy stands beside the
    // row: placed by the same `clampBeside`, against this copy's right edge.
    const placeDetails = (): void => {
      placeDetailsPanel(drawn, measure, viewportOf(win));
    };
    wireDetailsEntry(drawn, placeDetails);
    const entry = detailsEntry(drawn);
    if (detailsOpen && entry !== null && !entry.hidden) {
      entry.classList.add("open");
      placeDetails();
    }
    if (scrolls !== null) restoreScrollTops(scrolls);
    if (kept !== null) restoreFields(kept);
    if (wasKey !== message.key) {
      log.debug("the page drew a sidebar popup over the feed", {
        operation: "page.sidebar-popup.show",
        verbosity: "verbose",
        context: { key: message.key, top: placement.top, max_height: placement.maxHeight },
      });
    }
  };

  const onMessage = (message: SidebarPopupMessage): void => {
    if (message.kind === "dismissKey") env.sidebarDismissKey?.();
    else if (message.kind === "show") show(message);
    else if (message.key === key) {
      clear();
      last = null;
    }
  };
  const stopMessages = transport.onMessage(onMessage);
  doc.addEventListener("pointerdown", onPointerDown, { capture: true });
  win.addEventListener("blur", onBlur);
  layer.addEventListener("click", onClick);
  layer.addEventListener("input", onInput);
  const unregister = overlayDismissal(doc).register({
    name: "sidebar-popup",
    holds: (node) => layer.contains(node),
    close: closeWhileOpen(() => key !== null, () => dismiss("dismissKey")),
  });
  const stopOffset = (env.onOffset ?? (() => () => undefined))((pixels) => {
    offset = pixels;
    if (last !== null && key === last.key) show(last);
  });

  return {
    shown: () => key,
    dispose() {
      stopOffset();
      unregister();
      doc.removeEventListener("pointerdown", onPointerDown, { capture: true });
      win.removeEventListener("blur", onBlur);
      layer.removeEventListener("click", onClick);
      layer.removeEventListener("input", onInput);
      stopMessages();
      transport.close();
      clear();
      layer.remove();
    },
  };
}

// ---------------------------------------------------------------------------
// The sidebar's side: the mirror that hands its panels over.
// ---------------------------------------------------------------------------

/** The sidebar's handing-over of its open row panels. */
export interface PopupMirror {
  /** Panel DETAIL of row KEY opened beside its line LINE: draw it over the feed, and keep it current. */
  show(key: string, detail: HTMLElement, line: HTMLElement): void;
  /** Row KEY's panel moved with its line (a scroll, a resize): place it again. */
  place(key: string): void;
  /** Row KEY's panel closed. */
  hide(key: string): void;
  /** Tell LISTENER, WHY, every time the page asks to let go of the open panel; answers the stop. */
  onDismissed(listener: (why: string) => void): () => void;
  /** Whether the page last said the pointer is on its copy of the open panel. */
  pointerOnCopy(): boolean;
  /** Tell the shown page the reader pressed a dismiss key in the sidebar, so it closes its overlays. */
  dismissKey(): void;
  dispose(): void;
}

/** What the mirror needs from its environment, injectable for tests. */
export interface PopupMirrorEnv {
  readonly transport: PopupTransport<SidebarPopupMessage, PagePopupMessage>;
  /** Watch EL's subtree, calling FN on every change; the page's own mutation observer when omitted. Answers the stop. */
  readonly watch?: (el: Element, fn: () => void) => () => void;
  /** Whether this page holds the focus; the document's own `hasFocus` when omitted. */
  readonly hasFocus?: () => boolean;
}

function observeSubtree(el: Element, fn: () => void): () => void {
  // THE PAGE'S OWN OBSERVER (dom.ts), disconnected as the page hides.
  const observer = pageMutationObserver(el.ownerDocument, fn);
  observer.observe(el, { subtree: true, childList: true, characterData: true, attributes: true });
  return () => observer.disconnect();
}

/** Hand the sidebar's open panels to the shown page over TRANSPORT. */
export function createPopupMirror(env: PopupMirrorEnv): PopupMirror {
  const { transport } = env;
  const watch = env.watch ?? observeSubtree;
  const hasFocus = env.hasFocus ?? ((): boolean => document.hasFocus());
  let open: { key: string; detail: HTMLElement; line: HTMLElement; stop: () => void; onCopy: boolean } | null = null;
  /** The revision of the last panel posted, which every gesture on the page's copy names. */
  let revision = 0;

  const post = (): void => {
    if (open === null) return;
    const box = open.line.getBoundingClientRect();
    revision += 1;
    const message: ShowPopupMessage = {
      kind: "show",
      key: open.key,
      revision,
      html: open.detail.outerHTML,
      top: box.top,
      bottom: box.bottom,
    };
    transport.post(message);
  };

  const close = (): void => {
    if (open === null) return;
    open.stop();
    const message: HidePopupMessage = { kind: "hide", key: open.key };
    transport.post(message);
    open = null;
  };

  const dismissals = createListeners<[string]>();

  // THE POINTER ON THE PAGE'S COPY IS THE POINTER ON THIS PANEL: replayed as
  // the panel's own enter and leave, which the row's hover owner listens to.
  // A PRESS OUTSIDE THE COPY is the user leaving the popup: its listeners
  // (sidebar/transients.ts) let go of it.
  /** Replay the gesture MESSAGE names on the open panel's own element. */
  const replay = (detail: HTMLElement, message: PopupClickMessage | PopupInputMessage): void => {
    if (message.revision !== revision) {
      log.info("dropped a gesture on a copy of a sidebar popup the sidebar has since redrawn", {
        operation: "sidebar.popup-mirror.stale-gesture",
        context: { key: message.key, gesture: message.kind, revision: message.revision, current: revision },
      });
      return;
    }
    // THE SAME REVISION IS THE SAME MARKUP: a path that names nothing here,
    // or names the wrong kind of element, is a copy that is not this panel's.
    const el = elementAt(detail, message.path);
    const fits =
      message.kind === "click"
        ? el instanceof HTMLElement
        : el instanceof HTMLInputElement || el instanceof HTMLTextAreaElement;
    if (!fits) {
      log.error("a gesture on the page's copy of a sidebar popup names no such element in the panel", {
        operation: "sidebar.popup-mirror.gesture-unresolved",
        context: { key: message.key, gesture: message.kind, path: message.path.join("/"), found: el?.tagName ?? null },
      });
      throw new Error(`agent-repl: a ${message.kind} on the page's copy of '${message.key}' names no such element`);
    }
    log.debug("replaying a gesture on the page's copy of a sidebar popup", {
      operation: "sidebar.popup-mirror.gesture",
      context: { key: message.key, gesture: message.kind, path: message.path.join("/") },
    });
    if (message.kind === "click") {
      (el as HTMLElement).click();
      return;
    }
    const field = el as HTMLInputElement | HTMLTextAreaElement;
    field.value = message.value;
    field.dispatchEvent(new Event("input", { bubbles: true }));
  };

  const onMessage = (message: PagePopupMessage): void => {
    if (open === null || message.key !== open.key) return;
    switch (message.kind) {
      case "dismiss":
        // THE RAIL TOOK THE FOCUS BACK: the press that blurred the page is
        // the rail's own, which its dropdowns judge.
        if (message.cause === "blur" && hasFocus()) {
          log.debug("the page lost the focus to the rail; the rail judges the press", {
            operation: "sidebar.popup-mirror.page-blur-to-rail",
            context: { key: message.key },
          });
          return;
        }
        dismissals.notify(DISMISS_WHY[message.cause]);
        return;
      case "pointer":
        open.onCopy = message.inside;
        open.detail.dispatchEvent(new MouseEvent(message.inside ? "mouseenter" : "mouseleave"));
        return;
      case "click":
      case "input":
        replay(open.detail, message);
        return;
    }
  };
  const stopMessages = transport.onMessage(onMessage);

  return {
    show(key, detail, line) {
      if (open !== null && open.key === key && open.detail === detail) {
        post();
        return;
      }
      close();
      open = { key, detail, line, stop: watch(detail, post), onCopy: false };
      post();
    },
    place(key) {
      if (open !== null && open.key === key) post();
    },
    hide(key) {
      if (open !== null && open.key === key) close();
    },
    onDismissed(listener) {
      return dismissals.add(listener);
    },
    pointerOnCopy() {
      return open?.onCopy ?? false;
    },
    dismissKey() {
      const message: DismissKeyPopupMessage = { kind: "dismissKey" };
      transport.post(message);
    },
    dispose() {
      close();
      dismissals.clear();
      stopMessages();
      transport.close();
    },
  };
}
