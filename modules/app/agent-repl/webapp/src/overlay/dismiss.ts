/**
 * dismiss — THE ONE WAY EVERY POPUP OVER THE FEED IS DISMISSED BY A KEY
 * (owner request, 2026-11-27): Enter or Escape pressed anywhere closes every
 * overlay that stands, as the news digest always closed on a send.
 *
 * ONE LISTENER PER DOCUMENT, OWNED HERE. Every overlay a document draws over
 * the feed (the news digest, the image overlay, a bubble expanded over the
 * webapp, the topbar's reveals, a link's hover popup, a tooltip, the
 * sidebar's panels the webhost draws) registers how it closes with its
 * document's dismissal (`overlayDismissal`), and none listens for the keys
 * itself: an overlay that registers cannot be missed by the keys, and the
 * keys cannot mean one thing over one overlay and another over the next.
 *
 * THE KEY REACHES THE OTHER DOCUMENTS. The feed's page, the webhost and the
 * sidebar are separate documents, and the key is pressed in only one of them,
 * so each document's wiring subscribes (`onDismissKey`) and tells the others,
 * which close theirs with `dismiss`. `dismiss` tells no subscriber, so a
 * relayed dismissal never echoes back. Emacs's composer is no document at
 * all: its RET and escape reach the shown page through the webhost
 * (`dismissOverlays`, host/protocol.ts), which calls `dismiss`.
 *
 * A KEY TYPED INTO AN OVERLAY'S OWN TEXT FIELD IS THE FIELD'S: Enter in a
 * popup's name box sends the name, and closes nothing. Anywhere else, in a
 * text field or not, the key dismisses, and a dismissal that closed something
 * outside a text field consumes the key, so it activates nothing hidden under
 * the overlay it closed.
 */
import { createListeners } from "../listeners.js";
import { createLogger } from "../log.js";
import { perDocument } from "../per-document.js";

const log = createLogger("webapp.overlay.dismiss");

/** The keys that dismiss every overlay. */
export const DISMISS_KEYS: ReadonlySet<string> = new Set(["Enter", "Escape"]);

/** One overlay, as its document's dismissal holds it. */
export interface Overlay {
  /** What it is, for the log ("news-digest", "image-overlay"). */
  readonly name: string;
  /** Whether NODE is inside the overlay. */
  readonly holds: (node: Node) => boolean;
  /** Close it for CAUSE. Answers whether it stood; one that does not stand does nothing. */
  readonly close: (cause: string) => boolean;
}

/** A document's dismissal. */
export interface OverlayDismissal {
  /** Hold OVERLAY until the answered stop. */
  register(overlay: Overlay): () => void;
  /** Close every registered overlay for CAUSE, telling no subscriber. Answers the names of those that stood. */
  dismiss(cause: string): string[];
  /** Tell LISTENER, with the key's cause, every dismiss key this document's dismissal answers; answers the stop. */
  onDismissKey(listener: (cause: string) => void): () => void;
  /** The names of the overlays held now, in the order they registered. */
  registered(): string[];
}

/** Whether NODE is a field the reader types into. */
function isTextField(node: Node | null): boolean {
  if (!(node instanceof HTMLElement)) return false;
  return node.nodeName === "INPUT" || node.nodeName === "TEXTAREA" || node.isContentEditable;
}

/** The cause a dismiss KEY is recorded with. */
export function dismissKeyCause(key: string): string {
  return `${key} pressed`;
}

/** Make DOC's dismissal, listening on DOC for the keys. */
function makeDismissal(doc: Document): OverlayDismissal & { stop(): void } {
  const overlays: Overlay[] = [];
  const keyListeners = createListeners<[string]>();

  const dismiss = (cause: string): string[] => {
    const closed = [...overlays].filter((overlay) => overlay.close(cause)).map((overlay) => overlay.name);
    if (closed.length > 0) {
      log.info("closed every overlay over the feed on {cause}", {
        operation: "overlay.dismiss",
        context: { closed: closed.join(",") },
      }, { cause });
    }
    return closed;
  };

  const onKeydown = (event: KeyboardEvent): void => {
    if (!DISMISS_KEYS.has(event.key) || event.isComposing) return;
    if (event.altKey || event.ctrlKey || event.metaKey || event.shiftKey) return;
    const target = event.target instanceof Node ? event.target : null;
    const typed = isTextField(target);
    if (typed && target !== null && overlays.some((overlay) => overlay.holds(target))) {
      log.debug("a dismiss key typed into an overlay's own field is the field's", {
        operation: "overlay.dismiss-key-own-field",
        context: { key: event.key },
      });
      return;
    }
    const cause = dismissKeyCause(event.key);
    const closed = dismiss(cause);
    if (closed.length > 0 && !typed) event.preventDefault();
    keyListeners.notify(cause);
  };
  doc.addEventListener("keydown", onKeydown);

  return {
    register(overlay) {
      overlays.push(overlay);
      return () => {
        const at = overlays.indexOf(overlay);
        if (at >= 0) overlays.splice(at, 1);
      };
    },
    dismiss,
    onDismissKey(listener) {
      const stop = keyListeners.add(listener);
      return () => {
        stop();
      };
    },
    registered: () => overlays.map((overlay) => overlay.name),
    stop() {
      doc.removeEventListener("keydown", onKeydown);
      overlays.length = 0;
      keyListeners.clear();
    },
  };
}

/** DOC's one dismissal, made on first use and stopped with its page. */
export const overlayDismissal: (doc: Document) => OverlayDismissal = perDocument(makeDismissal, (made) => made.stop());

/** An overlay whose box is ELEMENT: it holds what ELEMENT contains. */
export function boxedOverlay(name: string, element: HTMLElement, close: (cause: string) => boolean): Overlay {
  return { name, holds: (node) => element.contains(node), close };
}

/**
 * An overlay's close, for one that stands while IS_OPEN says so: CLOSE runs
 * only then, and the answer is whether it stood.
 */
export function closeWhileOpen(isOpen: () => boolean, close: (cause: string) => void): (cause: string) => boolean {
  return (cause) => {
    if (!isOpen()) return false;
    close(cause);
    return true;
  };
}
