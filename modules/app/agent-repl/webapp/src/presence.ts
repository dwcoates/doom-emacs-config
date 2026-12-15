/**
 * presence — WHETHER ANYONE CAN SEE THIS PAGE, from both of the things that
 * decide it.
 *
 * A workspace page lives in a web view of its own in Emacs (host/protocol.ts).
 * Two facts decide whether the reader can see it:
 *
 *   - EMACS shows it: only the page of the workspace the user stands in is
 *     shown; every other page is held, live and attached to the frame, hidden.
 *     Emacs tells the page (embed.ts). A page NOT in Emacs (opened on its own,
 *     as tests and dev mode do) is shown by definition;
 *   - the DOCUMENT is visible: WebKit reports the whole web view hidden when
 *     Emacs is not on screen.
 *
 * A page is SEEN when both say yes, and persistent wifi's lid-closed quiet
 * state (quiet.ts) does not stand: with the lid closed nobody sees any page. Everything that used to read
 * `document.visibilityState` to decide whether a reader can see the page
 * (the rail's unseen hold, the auto-collapse on leaving, the rail's wall-clock
 * phase) reads this instead, because Emacs keeps every page's web view
 * attached, so WebKit reports its document visible, shown or not.
 */
import { createListeners } from "./listeners.js";
import { perDocument } from "./per-document.js";
import { pageQuiet, type Quiet } from "./quiet.js";
import { emacsMessageHandler } from "./host/emacs-handler.js";

/** What changed when a listener is told. */
export type PresenceCause = "visibility" | "host" | "quiet";

/** Told when the page's seen state may have changed. */
type PresenceListener = (seen: boolean, cause: PresenceCause) => void;

/** The page's presence, as its readers see it. */
export interface Presence {
  /** Whether the reader can see the page now. */
  seen(): boolean;
  /** Whether the host shows the page (always, for a page in no host). */
  shown(): boolean;
  /** Tell LISTENER on every change of either fact; answers the unsubscribe. */
  onChange(listener: PresenceListener): () => void;
  /** Whether the page sits in a web view of Emacs's own, rather than on its own. */
  readonly embedded: boolean;
  /**
   * When the user's switch that made the current show began (wall-clock Unix
   * milliseconds), or null when it was not a switch the user made in Emacs, or
   * the page is hidden. Set before listeners hear the show.
   */
  switchStartedAt(): number | null;
  /**
   * When the reload that loaded this page began (wall-clock Unix
   * milliseconds), or null when no reload loaded it.
   */
  reloadStartedAt(): number | null;
  /**
   * When Emacs found the workspace's host stream taken by a daemon change
   * (wall-clock Unix milliseconds), handed with the load that followed, or
   * null when no daemon change loaded this page (viewed-downtime.ts).
   */
  downtimeStartedAt(): number | null;
}

/** The presence plus the one writer the host link holds. */
export interface PresenceSource extends Presence {
  /**
   * The host showed (true) or hid (false) this page; a show the user's switch
   * made carries when that switch began (switchStartedAt).
   */
  setShown(shown: boolean, switchStartedAtMs?: number | null): void;
  /** The host said a reload that began at STARTEDATMS loaded this page. */
  setReloadStartedAt(startedAtMs: number): void;
  /** The host said a daemon change that began at STARTEDATMS took this page's workspace's daemon. */
  setDowntimeStartedAt(startedAtMs: number): void;
  /** Stop listening to the document. */
  dispose(): void;
}

/**
 * The presence of the page in DOC. EMBEDDED is whether the page sits in a web
 * view of Emacs's own: an embedded page is not shown until Emacs says it is. QUIET is the
 * lid-closed quiet state, which no page is seen through; none is a page that
 * never quiets.
 */
export function createPresence(doc: Document, embedded: boolean, quiet?: Quiet): PresenceSource {
  let hostShown = !embedded;
  let switchStartedAtMs: number | null = null;
  let reloadStartedAtMs: number | null = null;
  let downtimeStartedAtMs: number | null = null;
  const listeners = createListeners<Parameters<PresenceListener>>();
  const visible = (): boolean => doc.visibilityState === "visible";
  const seen = (): boolean => hostShown && visible() && quiet?.quiet() !== true;
  const tell = (cause: PresenceCause): void => {
    const now = seen();
    listeners.notify(now, cause);
  };
  const onVisibility = (): void => tell("visibility");
  doc.addEventListener("visibilitychange", onVisibility);
  const stopQuiet = quiet?.onChange(() => tell("quiet"));
  return {
    embedded,
    seen,
    shown: () => hostShown,
    switchStartedAt: () => switchStartedAtMs,
    reloadStartedAt: () => reloadStartedAtMs,
    downtimeStartedAt: () => downtimeStartedAtMs,
    onChange(listener) {
      return listeners.add(listener);
    },
    setShown(shown, startedAtMs = null) {
      if (shown === hostShown) return;
      hostShown = shown;
      switchStartedAtMs = shown ? startedAtMs : null;
      tell("host");
    },
    setReloadStartedAt(startedAtMs) {
      reloadStartedAtMs = startedAtMs;
    },
    setDowntimeStartedAt(startedAtMs) {
      downtimeStartedAtMs = startedAtMs;
    },
    dispose() {
      doc.removeEventListener("visibilitychange", onVisibility);
      stopQuiet?.();
      listeners.clear();
    },
  };
}

/** The presence of each page, keyed by its document: one per page. */
const presenceOf = perDocument(
  (doc) => createPresence(doc, pageIsEmbedded(window), pageQuiet(doc)),
  (presence) => presence.dispose(),
);

/** Whether this page runs in a web view of Emacs's own, which shows and hides it. */
export function pageIsEmbedded(win: Window): boolean {
  return emacsMessageHandler(win) !== undefined;
}

/** The presence of this page: one per page (per document), made on first use. */
export function pagePresence(): PresenceSource {
  return presenceOf(document);
}
