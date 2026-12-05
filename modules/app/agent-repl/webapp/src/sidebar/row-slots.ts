/**
 * row-slots — THE ONE READ of a roster row's painted slots: every slot a row
 * draws empty and the roster drawer fills from the push (the tab numbers, the
 * recency gutters) is found here, each with the workspace of the row it sits
 * in, so no painter can resolve a slot's row some other way. A space's header
 * is its lead's row (`SPACE_LEAD_ATTRIBUTE`), so a slot it draws is its lead's.
 */
import { queryAll } from "../dom.js";
import { createLogger } from "../log.js";

const log = createLogger("webapp.sidebar.row-slots");

/** The attribute a space's header names its lead's `WorkspaceRef.id` on: the header is the lead's row. */
export const SPACE_LEAD_ATTRIBUTE = "data-space-lead";

/** One painted slot and the `WorkspaceRef.id` of the row it sits in. */
export interface RowSlot {
  slot: HTMLElement;
  id: string;
}

/**
 * Every slot of CLASS_NAME under ROOT, each with its row's workspace id (a
 * space's header's, its lead's). A slot outside any roster row or header is a
 * drawing defect: it is recorded at error under
 * OPERATION, with CONTEXT, and thrown.
 */
export function rowSlots(root: ParentNode, className: string, operation: string, context: Record<string, unknown>): RowSlot[] {
  return queryAll<HTMLElement>(root, `.${className}`).map((slot) => {
    const owner = slot.closest(`[data-roster-row], [${SPACE_LEAD_ATTRIBUTE}]`);
    const id = owner?.getAttribute("data-roster-row") ?? owner?.getAttribute(SPACE_LEAD_ATTRIBUTE);
    if (id === undefined || id === null) {
      log.error("a {class_name} slot sits outside any roster row", { operation, context }, { class_name: className });
      throw new Error(`sidebar ${className}: a slot outside any roster row`);
    }
    return { slot, id };
  });
}
