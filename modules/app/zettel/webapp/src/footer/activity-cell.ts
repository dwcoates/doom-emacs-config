/**
 * activity-cell — the strip's activity cell as an element: the one elastic
 * segment every strip draws exactly once, whichever line it holds (the
 * daemon's, the client's own verdict, or a page-local line standing in for the
 * daemon's).
 *
 * ONE SHAPE FOR EVERY LINE. Each drawer builds its cell here, and each line
 * that stands in for the daemon's replaces the strip's one cell here, so a
 * cell drawn by hand with another class list cannot be missed by an overlay.
 */
import type { Ticker } from "../clock.js";
import { tick } from "../feed/ticking.js";
import { createLogger } from "../log.js";

const log = createLogger("webapp.footer.activity-cell");

/** The class every activity cell wears, and the one an overlay looks for. */
export const ACTIVITY_CELL_CLASS = "footer-activity";

/** An empty activity cell: elastic, ellipsized, and findable by an overlay. */
export function activityCell(): HTMLElement {
  const cell = document.createElement("div");
  cell.className = `pfooter-cell pfooter-grow ${ACTIVITY_CELL_CLASS}`;
  return cell;
}

/** One line drawn for the cell: its kind, the line, and its age if it has one. */
export interface DrawnLine {
  /** The kind of line, stamped on the cell as `data-arm`. */
  readonly arm: string;
  readonly line: HTMLElement;
  readonly age: HTMLElement | null;
}

/**
 * The activity cell holding DRAWN.
 *
 * THE WHOLE LINE IS THE CELL'S HOVER. The cell is the strip's one elastic
 * segment and ellipsizes by design, so whatever it cannot fit is otherwise
 * unreachable. The title is read off the DRAWN line rather than recomposed, so
 * it can never say something the cell does not, and it rides the shared ticker
 * so a countdown in it stays honest as it counts. Registered AFTER the line's
 * own clocks, so it reads their newest text and not the previous second's.
 */
export function lineCell(drawn: DrawnLine, ticker: Ticker): HTMLElement {
  const cell = activityCell();
  cell.setAttribute("data-arm", drawn.arm);
  cell.appendChild(drawn.line);
  if (drawn.age !== null) cell.appendChild(drawn.age);
  tick(cell, ticker, () => {
    cell.title = drawn.line.textContent ?? "";
  });
  return cell;
}

/**
 * Put CELL in place of STRIP's activity cell, which every strip draws exactly
 * once. A strip with none, or with more than one, is a defect: recorded at
 * error with the kind of line and the count found, then thrown, with STRIP
 * left as it was.
 */
export function replaceActivityCell(strip: HTMLElement, cell: HTMLElement): void {
  const cells = [...strip.children].filter((child) => child.classList.contains(ACTIVITY_CELL_CLASS));
  if (cells.length !== 1) {
    log.error("a line standing in for the activity found no single activity cell", {
      operation: "footer.activity-cell.not-one",
      context: { arm: cell.getAttribute("data-arm"), cells: cells.length },
    });
    throw new Error(`footer: a strip drew ${String(cells.length)} activity cells, not one`);
  }
  cells[0].replaceWith(cell);
}
