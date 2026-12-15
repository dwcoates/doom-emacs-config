/**
 * sidebar-offset — HOW FAR BELOW THE SIDEBAR'S TOP THIS PAGE'S VIEW STARTS.
 *
 * The sidebar is a web view of its own, in a window that runs the frame's
 * whole height, and each workspace page is a web view of its own beside it
 * (host/protocol.ts). A sidebar row's popups are drawn by the page shown
 * beside it, their top on the row's line (agentrepl.v1.SidebarPopupRowLine),
 * and a row at height Y in the sidebar stands at Y minus this offset in the
 * page. Emacs measures both windows and tells every page (`sidebarOffset`),
 * and replays it on each page's hello; zero while both start at the frame's
 * top. This is where the page's readers take it from.
 */
import { createListeners } from "../listeners.js";
import { createLogger } from "../log.js";
import { perDocument } from "../per-document.js";

const log = createLogger("webapp.host.sidebar-offset");

/** The page's sidebar offset, as its readers see it. */
export interface SidebarOffset {
  /** The offset Emacs last told, in CSS pixels; zero until it tells one. */
  pixels(): number;
  /** Tell LISTENER every offset Emacs tells from now on; answers the unsubscribe. */
  onChange(listener: (pixels: number) => void): () => void;
}

/** The offset plus the one writer the page's link to Emacs holds. */
export interface SidebarOffsetSource extends SidebarOffset {
  /** Emacs told PIXELS. */
  set(pixels: number): void;
}

/** A fresh offset, zero until Emacs tells one. */
export function createSidebarOffset(): SidebarOffsetSource {
  let current = 0;
  const listeners = createListeners<[number]>();
  return {
    pixels: () => current,
    onChange(listener) {
      return listeners.add(listener);
    },
    set(pixels) {
      if (pixels === current) return;
      current = pixels;
      log.debug("Emacs told the sidebar's offset from this page's view", {
        operation: "page.sidebar-offset",
        context: { pixels },
      });
      listeners.notify(pixels);
    },
  };
}

/** The offset of each page, keyed by its document: one per page. */
const sidebarOffsetOf = perDocument(() => createSidebarOffset());

/** The sidebar offset of DOC's page: one per page (per document), made on first use. */
export function pageSidebarOffset(doc: Document = document): SidebarOffsetSource {
  return sidebarOffsetOf(doc);
}
