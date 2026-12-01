/**
 * The topbar's reveal layer: one open reveal at a time, always below the strip.
 *
 * WHY A LAYER RATHER THAN A CHILD OF EACH CONTROL. Every push replaces the
 * strip WHOLE — that is the contract for every component in this app — so a
 * reveal parented to its button would be destroyed by the next topbar push,
 * which arrives whenever a token count moves. The layer is a sibling of the
 * strip that survives redraws.
 *
 * AND WHY IT REMEMBERS BY NAME. A reveal the reader opened must survive the
 * pushes that arrive while they are reading it, but its CONTENT must be the new
 * push's — a stale model list is a list of models that may no longer be
 * offered. So each control REGISTERS its reveal as it is drawn (name, the
 * anchor's name, a body builder closed over THIS push's view), and `refresh()`
 * re-opens whatever was open from the entry the new draw just registered. A
 * reveal whose control is gone from the new view — the name's link menu, when
 * the links cleared — closes, because there is nothing left for it to belong
 * to.
 *
 * ONE AT A TIME, because these are menus: two open reveals would overlap under
 * a strip only a few hundred pixels wide, and the reader has no way to say
 * which one they meant.
 *
 * IT CLOSES ON A CLICK OUTSIDE, AND ON ENTER OR ESCAPE pressed anywhere
 * (overlay/dismiss.ts, which owns the keys for every overlay over the feed).
 * The click listener is on the document because the point is to catch clicks
 * the layer never sees.
 *
 * AND WHEN THE USER'S FOCUS LEAVES THE PAGE (focus-left.ts; owner request,
 * 2026-11-19): a click into another web view or Emacs window, the page
 * hidden, or a key or a click in the composer. The composer is an Emacs
 * buffer, so neither gesture above ever reaches the page from there.
 */
import { stopTicking } from "../feed/ticking.js";
import type { FocusLeft } from "../focus-left.js";
import { createLogger } from "../log.js";
import { boxedOverlay, closeWhileOpen, overlayDismissal } from "../overlay/dismiss.js";
import { clampReveal, type Rect } from "./clamp.js";
import { viewportOf } from "../placement.js";

const log = createLogger("webapp.topbar.reveal");

/** What a reveal draws, built fresh from the current view each time. */
export type RevealBody = () => HTMLElement;

/**
 * The attribute a reveal's anchor carries, so the layer can find it again. Its
 * value is a space-separated list of reveal names, because one element may
 * anchor several reveals (the heading anchors its session line and the long
 * summary's hover popup), and a single name would let the second mark erase
 * the first.
 */
export const ANCHOR_ATTRIBUTE = "data-reveal-anchor";

/**
 * How long the pointer must rest on a hover reveal's box before the reveal
 * opens: one second (owner ruling, 2026-12-01). A pointer that merely crosses
 * the box on its way elsewhere opens nothing.
 */
export const HOVER_REVEAL_DELAY_MS = 1000;

export interface RevealLayer {
  /** The open reveal's name, or null. */
  current(): string | null;
  /**
   * Record how NAME draws, without opening it. Every control calls this as it
   * is drawn, so a redraw can re-open whatever the reader had open.
   */
  register(name: string, anchorName: string, body: RevealBody): void;
  /** Record and open NAME, replacing whatever was open. */
  open(name: string, anchorName: string, body: RevealBody): void;
  /** Open NAME, or close it if it is already the open one. */
  toggle(name: string, anchorName: string, body: RevealBody): void;
  /**
   * Register NAME as BOX's hover reveal: it opens once the pointer has rested
   * on BOX for `HOVER_REVEAL_DELAY_MS`, and closes when the pointer leaves
   * both BOX and the reveal's panel. Leaving before the delay cancels it. A
   * hover never replaces another reveal the reader has open.
   */
  hover(box: HTMLElement, name: string, anchorName: string, body: RevealBody): void;
  /** Re-open whatever is open, from the entries the latest draw registered. */
  refresh(): void;
  /** Close whatever is open. */
  close(): void;
  dispose(): void;
}

/** How the layer reads geometry; replaced in tests, where jsdom reports zeros. */
export interface RevealGeometry {
  rectOf(element: HTMLElement): Rect;
  viewport(): { width: number; height: number };
}

const DOM_GEOMETRY: RevealGeometry = {
  rectOf: (element) => element.getBoundingClientRect(),
  viewport: () => viewportOf(),
};

/**
 * Mount the layer inside HOST (the topbar's own host, which is the reveal's
 * positioning context and where the anchors live).
 */
export function mountRevealLayer(
  host: HTMLElement,
  focusLeft: FocusLeft,
  geometry: RevealGeometry = DOM_GEOMETRY,
): RevealLayer {
  const layer = document.createElement("div");
  layer.className = "topbar-reveal-layer";
  host.append(layer);

  let openName: string | null = null;
  // An entry registered by `hover` carries the box whose pointer keeps it open,
  // the latest draw's box, since every push replaces the strip whole.
  const entries = new Map<string, { anchorName: string; body: RevealBody; hoverBox?: HTMLElement }>();
  // The one hover waiting out its delay. It is the layer's rather than the
  // box's, so a push that replaces the box mid-wait still leaves one timer
  // that the new box's leave cancels.
  let pendingHover: { name: string; timer: ReturnType<typeof setTimeout> } | null = null;

  const cancelHover = (why: string): void => {
    if (pendingHover === null) return;
    log.debug("cancelling the {name} hover reveal before its delay", {
      operation: "topbar.reveal-hover-cancel",
      context: { reveal: pendingHover.name, why },
    }, { name: pendingHover.name });
    clearTimeout(pendingHover.timer);
    pendingHover = null;
  };

  const clear = (): void => {
    // A reveal's rows may hold clock subscriptions (a detached tool's age, a
    // degraded window's "since"); dropped without this they would tick against
    // detached elements for the life of the page.
    stopTicking(layer);
    layer.replaceChildren();
  };

  const close = (): void => {
    if (openName === null) return;
    log.debug("closing the {open_name} reveal", {
      operation: "topbar.reveal-close",
      context: { reveal: openName },
    }, { open_name: openName });
    openName = null;
    clear();
  };

  const anchorFor = (anchorName: string): HTMLElement | null =>
    host.querySelector<HTMLElement>(`[${ANCHOR_ATTRIBUTE}~="${anchorName}"]`);

  /** Draw NAME's registered body under its anchor. */
  const render = (name: string): void => {
    const entry = entries.get(name);
    if (entry === undefined) {
      close();
      return;
    }
    const anchor = anchorFor(entry.anchorName);
    if (anchor === null) {
      // The control this reveal belongs to is gone from the new view. Closing
      // is the honest outcome: a menu floating under a strip that no longer
      // has the button it came from is a menu about nothing.
      log.info("the {name} reveal closed: its anchor is no longer drawn", {
        operation: "topbar.reveal-anchor-gone",
        context: { reveal: name, anchor: entry.anchorName },
      }, { name });
      close();
      return;
    }
    openName = name;
    clear();
    const panel = document.createElement("div");
    panel.className = "topbar-reveal";
    panel.setAttribute("data-reveal", name);
    panel.append(entry.body());
    layer.replaceChildren(panel);
    const hoverBox = entry.hoverBox;
    if (hoverBox !== undefined) {
      panel.addEventListener("pointerleave", (event) => {
        if (within(event.relatedTarget, hoverBox)) return;
        closeHover(name);
      });
    }

    // Measured AFTER the panel is in the document, because its own width is
    // what decides whether it has to slide left to stay on screen.
    const placement = clampReveal(
      geometry.rectOf(anchor),
      geometry.rectOf(panel),
      geometry.viewport(),
    );
    const hostRect = geometry.rectOf(host);
    // The layer sits inside the topbar's own box, so the viewport coordinates
    // the clamp works in are translated back into it.
    panel.style.left = `${placement.left - hostRect.left}px`;
    panel.style.top = `${placement.top - hostRect.top}px`;
    panel.style.maxHeight = `${placement.maxHeight}px`;
  };

  /** Whether NODE lies inside ELEMENT, the pointer's next target being null off the page. */
  const within = (node: EventTarget | null, element: Element | null): boolean =>
    node instanceof Node && element !== null && element.contains(node);

  /** Close NAME's hover reveal if it is the open one, leaving any other standing. */
  const closeHover = (name: string): void => {
    cancelHover("left");
    if (openName === name) close();
  };

  const onDocumentClick = (event: MouseEvent): void => {
    if (openName === null) return;
    const target = event.target;
    if (target instanceof Node && layer.contains(target)) return;
    // A click on an anchor reaches that anchor's own toggle handler, which runs
    // before this one bubbles here; closing unconditionally would make a second
    // click on the button close-then-reopen forever.
    if (target instanceof Element && target.closest(`[${ANCHOR_ATTRIBUTE}]`) !== null) return;
    close();
  };

  document.addEventListener("click", onDocumentClick);
  const unregister = overlayDismissal(host.ownerDocument).register(
    boxedOverlay(
      "topbar-reveal",
      layer,
      closeWhileOpen(() => openName !== null, close),
    ),
  );
  const stopFocusLeft = focusLeft.onLeft(close);

  return {
    current: () => openName,

    register(name, anchorName, body): void {
      entries.set(name, { anchorName, body });
    },

    open(name, anchorName, body): void {
      log.debug("opening the {name} reveal", {
        operation: "topbar.reveal-open",
        context: { reveal: name },
      }, { name });
      cancelHover("opened");
      entries.set(name, { anchorName, body });
      render(name);
    },

    toggle(name, anchorName, body): void {
      cancelHover("toggled");
      if (openName === name) {
        close();
        return;
      }
      entries.set(name, { anchorName, body });
      log.debug("opening the {name} reveal on a toggle", {
        operation: "topbar.reveal-open",
        context: { reveal: name },
      }, { name });
      render(name);
    },

    hover(box, name, anchorName, body): void {
      entries.set(name, { anchorName, body, hoverBox: box });
      box.addEventListener("pointerenter", () => {
        if (openName !== null || pendingHover !== null) return;
        const timer = setTimeout(() => {
          pendingHover = null;
          log.debug("opening the {name} reveal after the pointer rested on its box", {
            operation: "topbar.reveal-open",
            context: { reveal: name, delay_ms: HOVER_REVEAL_DELAY_MS },
          }, { name });
          render(name);
        }, HOVER_REVEAL_DELAY_MS);
        pendingHover = { name, timer };
      });
      box.addEventListener("pointerleave", (event) => {
        const panel = layer.querySelector(`[data-reveal="${name}"]`);
        if (within(event.relatedTarget, panel)) return;
        closeHover(name);
      });
    },

    refresh(): void {
      if (openName === null) return;
      render(openName);
    },

    close,

    dispose(): void {
      cancelHover("disposed");
      document.removeEventListener("click", onDocumentClick);
      unregister();
      stopFocusLeft();
      openName = null;
      entries.clear();
      stopTicking(layer);
      layer.remove();
    },
  };
}
