/**
 * expiry — the ONE re-render the footer schedules for itself: the instant the
 * editor notice it is drawing ends.
 *
 * NOTHING PUSHES WHEN A NOTICE ENDS: it is the page's own line, live for a
 * fixed window on the page's clock (editor-notice.ts). So without this timer
 * the cell would keep drawing an ended notice until some unrelated push
 * happened to arrive. What is drawn is a pure function of the last push and
 * the client's clock, and this is what makes the clock's side of that function
 * take effect on time.
 *
 * EXACTLY ONE TIMER, NEVER A POLL. A draw that picks the notice schedules its
 * end; every draw first cancels whatever the previous one scheduled, so a
 * newer push (or a panel click, or a verdict redraw) replaces the pending
 * re-render rather than stacking a second one beside it. When the timer fires
 * it is forgotten before the re-render runs, and that re-render (the clock now
 * past the instant) draws what the notice covered and schedules nothing.
 */
import type { Ticker } from "../clock.js";
import { createLogger } from "../log.js";

const log = createLogger("webapp.footer.expiry");

/** The mount's one pending re-render. */
export interface NoticeExpiry {
  /** Re-render at EXPIRESATMS (epoch ms), replacing any pending re-render. */
  schedule(expiresAtMs: number): void;
  /** Drop the pending re-render, if any; every draw starts with it. */
  cancel(): void;
  /** Whether a re-render is pending; for the suite's assertions and logs. */
  pending(): boolean;
}

/**
 * Build the mount's expiry timer. ONEXPIRE is the re-render; TICKER is the
 * page's one clock, read for the delay so the instant and the comparison the
 * draw made share a source.
 */
export function createNoticeExpiry(ticker: Ticker, onExpire: () => void): NoticeExpiry {
  let handle: ReturnType<typeof setTimeout> | null = null;
  let scheduledAtMs: number | null = null;

  const cancel = (): void => {
    if (handle === null) return;
    clearTimeout(handle);
    log.debug("cancelled the pending editor notice expiry", {
      operation: "footer.notice-expiry-cancelled",
      context: { expires_at_ms: scheduledAtMs },
    });
    handle = null;
    scheduledAtMs = null;
  };

  return {
    schedule(expiresAtMs: number): void {
      cancel();
      const delayMs = Math.max(0, expiresAtMs - ticker.now());
      log.debug("scheduled the re-render that ends the editor notice", {
        operation: "footer.notice-expiry-scheduled",
        context: { expires_at_ms: expiresAtMs, delay_ms: delayMs },
      });
      scheduledAtMs = expiresAtMs;
      handle = setTimeout(() => {
        log.debug("the drawn editor notice ended; redrawing the activity cell", {
          operation: "footer.notice-expired",
          context: { expires_at_ms: expiresAtMs },
        });
        handle = null;
        scheduledAtMs = null;
        onExpire();
      }, delayMs);
    },
    cancel,
    pending(): boolean {
      return handle !== null;
    },
  };
}
