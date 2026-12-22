/**
 * moved — "workspace moved to 127.0.0.1:8123", the page's terminal line, drawn
 * in the strip's activity cell.
 *
 * THE MOVE IS READ IN THE FOOTER (owner request, 2026-11-25), not in a banner
 * over the feed: when the daemon serving this workspace runs another webapp
 * build, the lifecycle goes quiet until the host reloads the view
 * (lifecycle.ts `goQuiet`), and the footer's activity cell says where the
 * workspace went. The address is drawn because it is the ONE fact the reader
 * may need: if the host does not reload the view, this is what tells them (or
 * whoever debugs it) where the workspace actually went.
 *
 * IT IS TERMINAL, SO IT STANDS OVER EVERY OTHER LINE: the daemon's, the
 * client's verdict and the page's own alike (footer.ts, `pageLine`). Nothing on
 * the page updates after it, so any line it covered would be stale.
 *
 * It is the page's own line, and nothing about it is ever pushed. The lifecycle
 * is mounted before the footer, so the move is held here
 * (`createWorkspaceMove`) and the footer reads it on every draw.
 */
import { createListeners } from "../listeners.js";
import { createLogger } from "../log.js";
import type { Ticker } from "../clock.js";
import { lineCell } from "./activity-cell.js";
import { textLine } from "./parts.js";

const log = createLogger("webapp.footer.moved");

/** The kind the moved line's cell wears as its `data-arm`. */
export const MOVED_ARM = "workspace-moved";

/** Where this page's workspace moved, as the lifecycle last heard it. */
export interface WorkspaceMove {
  /** The successor's address, or null while the workspace has not moved away. */
  current(): string | null;
  /** Record that the workspace moved to ADDRESS and this page went quiet. */
  moved(address: string): void;
  /** Be told every move; answers the unsubscribe. */
  subscribe(listener: () => void): () => void;
}

/** No move, until the lifecycle records one. */
export function createWorkspaceMove(): WorkspaceMove {
  let address: string | null = null;
  const listeners = createListeners();
  return {
    current: () => address,
    moved(to) {
      log.info("the workspace moved to {address}; drawing it as the footer's activity line", {
        operation: "footer.moved",
        context: { previous: address },
      }, { address: to });
      address = to;
      listeners.notify();
    },
    subscribe(listener) {
      return listeners.add(listener);
    },
  };
}

/** The activity cell saying the workspace moved to ADDRESS. */
export function drawMovedActivity(address: string, ticker: Ticker): HTMLElement {
  const cell = lineCell(
    { arm: MOVED_ARM, line: textLine("footer-activity-moved", `workspace moved to ${address}`), age: null },
    ticker,
  );
  cell.setAttribute("data-moved", address);
  return cell;
}
