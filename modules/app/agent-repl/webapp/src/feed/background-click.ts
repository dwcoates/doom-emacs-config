/**
 * background-click — a click on the feed OUTSIDE THE SELECTED ITEM ends the
 * feed's selection (owner ruling, 2026-09-23, widened 2026-12-01 from the
 * background alone to anywhere outside the selected item).
 *
 * While a row (a final response or a prompt) is selected the latest-visible
 * follow is held off (`TailFollow.selectionMoved`), so streaming rows cannot
 * pull the reader off the row they picked. The hold-off lasts until the reader
 * clicks outside the selected item: that click asks the DAEMON to clear the
 * selection (`SelectFeedRow` with the `clear` move, the move double-escape
 * sends), because the daemon owns the selection. Nothing is cleared here. The
 * daemon's `none.return_to_tail` push then reaches `applySelection`, which
 * ends the selection where the view stands (`selectionEnded`; owner ruling,
 * 2026-11-20): the follow resumes once the view stands at the tail.
 *
 * A REFUSED OR FAILED CLEAR is filed and logged by `selectFeedRow`.
 */
import { createLogger } from "../log.js";
import type { AppContext } from "../rpc/context.js";
import { guardMalformed } from "../rpc/guard.js";
import { CLICK_THROUGH_SELECTOR } from "../expand.js";
import { SELECTABLE_ATTRIBUTE } from "./bubble-selection.js";
import { feedRowOf } from "./row-id.js";
import { SELECTED_ROW_ATTRIBUTE } from "./selected-entry.js";
import { selectFeedRow } from "./select-feed-row.js";

const log = createLogger("webapp.feed.background-click");

/** What the chip's `request` evidence names this call as. */
export const CLEAR_REQUEST = "clear the feed selection";

/**
 * WHETHER A CLICK AT TARGET IS OUTSIDE THE SELECTED ITEM, inside the scroll
 * BOX, and so dismisses the selection (owner ruling, 2026-12-01: selecting is
 * done by clicking inside an item, deselecting by clicking anywhere in the feed
 * outside it). The one hit test.
 *
 * A click inside the box does NOT dismiss when it belongs to something else:
 * - the selected row's own bubble or card, whose click toggles it
 *   (bubble-selection.ts); only its full-width wrapper beside the bubble is
 *   outside it;
 * - a selectable row's bubble, whose click moves the selection there;
 * - a link or control, which acts on its own.
 * Everything else in the box is outside: the layout between rows, any other
 * bubble or card, and the held tray.
 */
export function isOutsideSelection(target: EventTarget | null, box: Element): boolean {
  if (!(target instanceof Element) || !box.contains(target)) return false;
  if (target.closest(CLICK_THROUGH_SELECTOR) !== null) return false;
  const selected = target.closest(`[${SELECTED_ROW_ATTRIBUTE}]`);
  if (selected !== null && box.contains(selected)) return target === selected;
  const row = feedRowOf(target);
  if (row === null || !box.contains(row) || target === row) return true;
  return !row.hasAttribute(SELECTABLE_ATTRIBUTE);
}

/**
 * Arm the click-to-clear on the scroll BOX. SELECTIONACTIVE answers whether the
 * daemon's last pushed selection names a row; a background click sends the clear
 * only then. Answers the uninstall.
 */
export function installBackgroundClear(
  box: HTMLElement,
  ctx: AppContext,
  selectionActive: () => boolean,
): () => void {
  const onClick = (event: MouseEvent): void => {
    if (!isOutsideSelection(event.target, box)) return;
    if (!selectionActive()) {
      log.debug("a click outside the selected item, with no selection to clear", {
        operation: "feed.background-click-idle",
        verbosity: "verbose",
      });
      return;
    }
    if (document.getSelection()?.isCollapsed === false) {
      // A drag that selected text ends in a click on the rows' common ancestor,
      // which is the background; it is a text selection, not a dismissal.
      log.debug("a text drag ended outside the selected item; the selection stands", {
        operation: "feed.background-click-text-drag",
      });
      return;
    }
    log.info("a click outside the selected item clears the selection", {
      operation: "feed.background-click-clear",
    });
    void guardMalformed(
      ctx,
      "feed.selection-clear",
      selectFeedRow(ctx, { case: "clear", value: {} }, CLEAR_REQUEST),
    );
  };
  box.addEventListener("click", onClick);
  return () => {
    box.removeEventListener("click", onClick);
  };
}
