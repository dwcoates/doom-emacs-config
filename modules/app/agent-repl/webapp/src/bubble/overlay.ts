/**
 * overlay — A BUBBLE EXPANDED OVER THE WHOLE WEBAPP (owner request,
 * 2026-10-28).
 *
 * A double click on a prompt or response bubble in the feed draws that
 * bubble's body large in a fixed overlay, so a table the bubble's width wraps
 * to pieces reads at the width of the window. The overlay holds a COPY of the
 * body as it stood at the click: the feed underneath is never moved, and the
 * overlay does not follow the bubble as it streams.
 *
 * IT COVERS THE WEBHOST'S OWN LAYERS TOO (the gate's band, the load button).
 * The page cannot draw past its own iframe, so it states, on its root, that an
 * overlay stands (`BUBBLE_OVERLAY_ATTRIBUTE`); the host link (host/embed.ts)
 * reports that to the webhost, which lifts the page's iframe above them while
 * it does. The sidebar is a web view of its own (host/sidebar-page.ts), in
 * another Emacs window, which the overlay does not cover.
 *
 * Enter or Escape closes it, pressed anywhere (overlay/dismiss.ts), Emacs's
 * composer included. A click on the scrim or on the close control closes it
 * too.
 */
import { createControl } from "../control.js";
import { createLogger } from "../log.js";
import { boxedOverlay, overlayDismissal } from "../overlay/dismiss.js";
import { INTERIM_RESPONSE_CLASS } from "../feed/cards/response.js";
import { BUBBLE_ROLE_ATTRIBUTE, BUBBLE_SELECTOR, BUBBLE_VARIANT_ATTRIBUTE } from "./draw.js";

const log = createLogger("webapp.bubble.overlay");

/** The attribute the page's root wears while an overlay stands. */
export const BUBBLE_OVERLAY_ATTRIBUTE = "data-bubble-overlay";

/** The classes and marks the overlay draws. */
export const BUBBLE_OVERLAY_HOST_CLASS = "expand-overlay";
export const BUBBLE_OVERLAY_PANEL_CLASS = "expand-pane";
export const BUBBLE_OVERLAY_CLOSE_ATTRIBUTE = "data-bubble-overlay-close";

const BODY_SELECTOR = ".bubble-body";

/** What the page holds of the overlay. */
export interface BubbleOverlayHandle {
  /** Take the overlay down, if one stands. Answers whether one did. */
  readonly close: (cause: string) => boolean;
  readonly dispose: () => void;
}

/** Mount the overlay: a double click inside FEEDSCROLL expands the bubble under it. */
export function mountBubbleOverlay(doc: Document, feedScroll: HTMLElement): BubbleOverlayHandle {
  log.debug("mounting the bubble overlay", { operation: "bubble-overlay.mount" });
  const host = doc.createElement("div");
  host.className = BUBBLE_OVERLAY_HOST_CLASS;
  host.setAttribute("data-component", "bubble-overlay");
  host.hidden = true;
  doc.body.append(host);

  const close = (cause: string): boolean => {
    if (host.hidden) return false;
    host.hidden = true;
    host.replaceChildren();
    doc.documentElement.removeAttribute(BUBBLE_OVERLAY_ATTRIBUTE);
    log.info("the bubble overlay closes on {cause}", { operation: "bubble-overlay.close", context: {} }, { cause });
    return true;
  };

  const open = (bubble: Element, body: Element): void => {
    const role = bubble.getAttribute(BUBBLE_ROLE_ATTRIBUTE) ?? "";
    const panel = doc.createElement("div");
    panel.className = BUBBLE_OVERLAY_PANEL_CLASS;
    panel.setAttribute("role", "dialog");
    panel.setAttribute(BUBBLE_ROLE_ATTRIBUTE, role);
    // The marks the stylesheet reads to set the text as the bubble sets it: the thinking and interim
    // working prose take the serif and the smaller size, and the panel sits outside `.bubble`.
    const variant = bubble.getAttribute(BUBBLE_VARIANT_ATTRIBUTE);
    if (variant !== null) panel.setAttribute(BUBBLE_VARIANT_ATTRIBUTE, variant);
    if (bubble.classList.contains(INTERIM_RESPONSE_CLASS)) panel.classList.add(INTERIM_RESPONSE_CLASS);
    panel.append(body.cloneNode(true));
    const control = createControl();
    control.className = "expand-close";
    control.setAttribute(BUBBLE_OVERLAY_CLOSE_ATTRIBUTE, "");
    control.setAttribute("aria-label", "close");
    control.textContent = "close";
    control.addEventListener("click", () => close("the close control"));
    host.replaceChildren(panel, control);
    host.hidden = false;
    doc.documentElement.setAttribute(BUBBLE_OVERLAY_ATTRIBUTE, role);
    log.info("a bubble is expanded over the webapp", { operation: "bubble-overlay.open", context: { role } });
  };

  const onDoubleClick = (event: MouseEvent): void => {
    if (!(event.target instanceof Element)) return;
    const bubble = event.target.closest(BUBBLE_SELECTOR);
    if (bubble === null || !feedScroll.contains(bubble)) return;
    const body = bubble.querySelector(BODY_SELECTOR);
    if (body === null) {
      log.debug("a double click on a bubble with no body expands nothing", { operation: "bubble-overlay.no-body" });
      return;
    }
    open(bubble, body);
  };
  const onHostClick = (event: MouseEvent): void => {
    if (event.target === host) close("a click on the scrim");
  };
  feedScroll.addEventListener("dblclick", onDoubleClick);
  host.addEventListener("click", onHostClick);
  const unregister = overlayDismissal(doc).register(boxedOverlay("bubble-overlay", host, close));

  return {
    close,
    dispose(): void {
      feedScroll.removeEventListener("dblclick", onDoubleClick);
      host.removeEventListener("click", onHostClick);
      unregister();
      close("dispose");
      host.remove();
    },
  };
}
