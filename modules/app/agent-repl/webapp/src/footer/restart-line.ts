/**
 * restart-line — "daemon restart scheduled · maintenance · in 4m 12s" and
 * "daemon restarting · rollout · expected back in 8s", the page's own line in
 * the strip's activity cell for as long as this page's daemon is going away.
 *
 * IT STANDS UNTIL THE RESTART IS OVER, UNDER EVERY STATUS (owner ruling,
 * 2026-12-22): over a deploy's progress and over the status's own line. Only
 * the reader's own hover, a live editor notice and the workspace's move are
 * drawn in its place (footer.ts, `pageLine`).
 *
 * THE PAGE DRAWS IT, NEVER THE DAEMON: it says that the daemon is gone, so the
 * daemon cannot be what pushes it. The lifecycle reads the schedule and the
 * announcement off `WatchDaemon` and holds the standing one here
 * (`createRestartStanding`); it is mounted before the footer, which reads it on
 * every draw. The countdown is the shared ticker's.
 */
import type { Ticker } from "../clock.js";
import { formatElapsed } from "../duration.js";
import { createListeners } from "../listeners.js";
import { createLogger } from "../log.js";
import { lineCell } from "./activity-cell.js";
import { footerClockSpan } from "./clock-span.js";

const log = createLogger("webapp.footer.restart-line");

/** A restart in play: one that is scheduled, or one that is happening. */
export interface RestartLine {
  /** Which of the two it is; drawn as the cell's `data-arm`. */
  readonly arm: "restartScheduled" | "restarting";
  /** The arm behind the words: the drain's reason, or the shutdown's cause. */
  readonly cause: string;
  /** Why, in words ("maintenance", "rollout", or the operator's own note). */
  readonly words: string;
  /** When it starts, or when the daemon is expected back; epoch ms. */
  readonly atMs: number;
}

/** The restart the lifecycle last heard of, held for the footer. */
export interface RestartStanding {
  /** The standing restart, or null while none is in play. */
  current(): RestartLine | null;
  /** Record LINE as the standing restart, or that none is (null). */
  stand(line: RestartLine | null): void;
  /** Be told every change; answers the unsubscribe. */
  subscribe(listener: () => void): () => void;
}

/** No restart, until the lifecycle records one. */
export function createRestartStanding(): RestartStanding {
  let standing: RestartLine | null = null;
  const listeners = createListeners();
  return {
    current: () => standing,
    stand(line) {
      if (line === null && standing === null) return;
      if (line === null) {
        log.info("no daemon restart is in play; the footer's restart line comes down", {
          operation: "footer.restart-line.cleared",
          context: { previous: standing?.arm },
        });
      } else {
        log.info("a daemon restart is in play; drawing it as the footer's activity line", {
          operation: "footer.restart-line",
          context: { arm: line.arm, cause: line.cause, words: line.words, at_ms: line.atMs },
        });
      }
      standing = line;
      listeners.notify();
    },
    subscribe(listener) {
      return listeners.add(listener);
    },
  };
}

/** The words before the reason, and before the time left, for each kind. */
const RESTART_WORDS: Readonly<Record<RestartLine["arm"], { lead: string; when: string }>> = {
  restartScheduled: { lead: "daemon restart scheduled", when: "in" },
  restarting: { lead: "daemon restarting", when: "expected back in" },
};

/**
 * The activity cell for LINE. Past its instant it reads "any moment now"
 * rather than counting up: the daemon's estimate has run out, which says
 * nothing new about when it returns.
 */
export function drawRestartActivity(line: RestartLine, ticker: Ticker): HTMLElement {
  const { lead, when } = RESTART_WORDS[line.arm];
  const text = document.createElement("span");
  text.className = "footer-activity-restart";
  text.append(
    `${lead} · ${line.words} · `,
    footerClockSpan(ticker, "countdown", "footer-restart-when", (span, nowMs) => {
      const remaining = line.atMs - nowMs;
      span.textContent = remaining > 0 ? `${when} ${formatElapsed(remaining)}` : "any moment now";
    }),
  );
  const cell = lineCell({ arm: line.arm, line: text, age: null }, ticker);
  cell.setAttribute("data-restart-cause", line.cause);
  return cell;
}
