/**
 * editor-notice — the editor's composer notices, drawn over the footer's
 * activity for five seconds.
 *
 * THE COMPOSER HAS NO MODE LINE (owner ruling, 2026-10-31), so a send that was
 * refused, rejected or failed is said here instead. EVERY NOTICE IS A REFUSAL,
 * A REJECTION OR A FAILURE (owner ruling, 2026-12-22): what went as asked is
 * the editor's log's, never a notice. They are raised mostly when the daemon
 * cannot be reached, so the daemon can never be the one to push them: Emacs
 * hands each to the page through the web view host (host/protocol.ts
 * `editorNotice`), and the page draws the line itself.
 *
 * IT COVERS EVERY OTHER LINE BUT THE WORKSPACE'S MOVE while it is live
 * (footer.ts, `pageLine`), because it answers what the reader just did.
 */
import type { Ticker } from "../clock.js";
import { createListeners } from "../listeners.js";
import { createLogger } from "../log.js";
import { lineCell } from "./activity-cell.js";
import { textLine } from "./parts.js";

const log = createLogger("webapp.footer.editor-notice");

/** How long a notice is drawn, in milliseconds (owner ruling, 2026-12-22). */
export const EDITOR_NOTICE_WINDOW_MS = 5000;

/** The kind the notice's cell wears as its `data-arm`. */
export const EDITOR_NOTICE_ARM = "editorNotice";

/** One notice the editor raised, with the instant the page received it. */
export interface EditorNotice {
  readonly text: string;
  /** When the page received it, epoch ms on the page's clock. */
  readonly atMs: number;
}

/** The editor's newest notice, as the page last heard it. */
export interface EditorNotices {
  /** The newest notice, or null when the editor never raised one. */
  current(): EditorNotice | null;
  /** Record TEXT as the newest notice, received at AT_MS. */
  raise(text: string, atMs: number): void;
  /** Be told every new notice; answers the unsubscribe. */
  subscribe(listener: () => void): () => void;
}

/** No notice, until the editor raises one. */
export function createEditorNotices(): EditorNotices {
  let newest: EditorNotice | null = null;
  const listeners = createListeners();
  return {
    current: () => newest,
    raise(text, atMs) {
      log.info("the editor raised a composer notice; drawing it over the footer's activity", {
        operation: "footer.editor-notice",
        context: { text, at_ms: atMs, expires_at_ms: atMs + EDITOR_NOTICE_WINDOW_MS },
      });
      newest = { text, atMs };
      listeners.notify();
    },
    subscribe(listener) {
      return listeners.add(listener);
    },
  };
}

/** NOTICE while it is live at NOW_MS, else null. */
export function liveEditorNotice(notice: EditorNotice | null, nowMs: number): EditorNotice | null {
  if (notice === null || nowMs >= notice.atMs + EDITOR_NOTICE_WINDOW_MS) return null;
  return notice;
}

/** The activity cell saying NOTICE, verbatim. */
export function drawEditorNoticeActivity(notice: EditorNotice, ticker: Ticker): HTMLElement {
  return lineCell(
    { arm: EDITOR_NOTICE_ARM, line: textLine("footer-activity-editor-notice", notice.text), age: null },
    ticker,
  );
}
