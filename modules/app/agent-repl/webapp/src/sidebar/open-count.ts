/**
 * open-count — THE OPEN HEADING'S COUNT (owner request, 2026-11-19):
 * "(unfolded/total)", where the total is every workspace the Open section
 * lists, folded or not, and unfolded is how many of them no fold hides.
 *
 * A repository section, a subsection and a row draw no count of their own:
 * each draws its fold indicator instead (`fold-hides.ts`, owner ruling
 * 2026-12-01).
 */
import type { RosterOpenCount, RosterOpenRowTab } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { MalformedView } from "../rpc/malformed.js";
import { tabNumber } from "./tab-numbers.js";

/** An Open-section count: every workspace a part lists, and the ones no fold hides. */
export interface OpenCount {
  workspaces: number;
  unfolded: number;
}

/** COUNT as drawn: "(unfolded/workspaces)". */
export function openCountText(count: OpenCount): string {
  return `(${count.unfolded}/${count.workspaces})`;
}

/**
 * The daemon's count U at PATH. More unfolded workspaces than workspaces is
 * malformed.
 */
export function drawRosterOpenCount(u: RosterOpenCount, path: string): OpenCount {
  if (u.unfolded > u.workspaces) {
    throw new MalformedView(`${path}.unfolded`, `${u.unfolded} unfolded of ${u.workspaces} workspaces`);
  }
  return { workspaces: u.workspaces, unfolded: u.unfolded };
}

/**
 * Whether an open row's TAB (at PATH) is numbered (`tabNumber`): no fold
 * hides the row, or one does and the row is surfaced.
 */
export function tabUnfolded(tab: RosterOpenRowTab | undefined, path: string): boolean {
  return tabNumber(tab, path) !== undefined;
}
