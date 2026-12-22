/**
 * gate-dock — THE STANDING GATE DOCKS AT THE PAGE'S VERY BOTTOM.
 *
 * A gate is a choice the user must answer before the conversation can go on,
 * and whose answer REPLACES the composer (owner, 2026-10-02). In Emacs the
 * webhost draws the shown workspace's gate (host/gate.ts) in the slot of the
 * input window Emacs hides, so a page in the webhost docks nothing. A page on
 * its own (a browser tab) docks its root feed's standing `FeedColdGate` row
 * here instead: `#gate-dock`, below the footer, its card's own height,
 * growing to fit a taller gate.
 *
 * THE CARD MOVES; THE ROW STAYS (card-dock.ts): the feed draws no inline
 * gate, and the card keeps every control and listener it was drawn with. The
 * row is retired when the gate is answered or retracted, and the dock hides.
 *
 * NEVER BESIDE EMACS'S COMPOSER (owner, 2026-12-22). In Emacs the dock is
 * withheld until Emacs says its input window gave way to the gate, and again
 * before that window is back (`setGateDockAdmitted`): a gate row left standing
 * by any fault is then undrawn, never drawn above the composer.
 *
 * Only a ROOT-feed gate docks: a sub-feed's rows belong to their bubble.
 */
import { createLogger } from "../log.js";
import { installCardDock, type CardDock } from "./card-dock.js";

const log = createLogger("webapp.feed.gate-dock");

/** The class the docked card wears. */
export const DOCKED_CARD_CLASS = "cold-gate-docked";
/** The class the docked card's (hidden) home row wears. */
export const DOCKED_ROW_CLASS = "gate-docked-row";
/**
 * The custom property a dock (the page's, or the webhost's gate) takes its
 * card's height from: the bordered composer's, as Emacs told it.
 */
export const DOCK_HEIGHT_PROPERTY = "--gate-dock-height";

/** Says how a dock's card fits a height too short for its plain layout: `tight` or `row` (styles.css). */
export const DOCK_FIT_ATTRIBUTE = "data-gate-fit";
/** The least card height, in pixels, that stacks the title, the token line and the buttons. */
export const DOCK_STACK_MIN_PIXELS = 60;
/** The least card height, in pixels, that also stacks an in-flight answer's line. */
export const DOCK_PENDING_MIN_PIXELS = 83;

/** Size DOCK's card to PIXELS, border included, saying how it fits where its plain layout does not. */
export function setDockHeight(dock: HTMLElement, pixels: number): void {
  dock.style.setProperty(DOCK_HEIGHT_PROPERTY, `${pixels}px`);
  if (pixels >= DOCK_PENDING_MIN_PIXELS) dock.removeAttribute(DOCK_FIT_ATTRIBUTE);
  else dock.setAttribute(DOCK_FIT_ATTRIBUTE, pixels < DOCK_STACK_MIN_PIXELS ? "row" : "tight");
}

/** Drop the height DOCK was given. */
export function clearDockHeight(dock: HTMLElement): void {
  dock.style.removeProperty(DOCK_HEIGHT_PROPERTY);
  dock.removeAttribute(DOCK_FIT_ATTRIBUTE);
}

/** Stands on a dock that may not be drawn, Emacs's composer being on screen (styles.css hides it). */
export const DOCK_WITHHELD_ATTRIBUTE = "data-gate-withheld";

/** Draw DOCK's standing gate while ADMITTED, and never while not. */
export function setGateDockAdmitted(dock: HTMLElement, admitted: boolean): void {
  if (dock.hasAttribute(DOCK_WITHHELD_ATTRIBUTE) === !admitted) return;
  dock.toggleAttribute(DOCK_WITHHELD_ATTRIBUTE, !admitted);
  log.info(
    admitted
      ? "Emacs's composer gave way to the gate; the dock may draw it"
      : "Emacs's composer is on screen; the dock draws no gate",
    { operation: "feed.gate-dock.admission", context: { admitted, standing: !dock.hidden } },
  );
}

/** What `installGateDock` hands back. */
export type GateDock = CardDock;

/** Record a gate's docking. */
function recordDocked(): void {
  log.info("a gate stands; its banner docks below the footer", {
    operation: "feed.gate-dock.docked",
  });
}

/**
 * Dock the root FEED's standing gate in DOCK while it stands. Watches both, so
 * every upsert, retirement and resolution is seen.
 */
export function installGateDock(feed: HTMLElement, dock: HTMLElement): GateDock {
  return installCardDock(feed, dock, {
    operation: "feed.gate-dock",
    noun: "gate's banner",
    standing: '.cold-gate[data-state="standing"]',
    stateAttributes: ["data-state"],
    cardClass: DOCKED_CARD_CLASS,
    rowClass: DOCKED_ROW_CLASS,
    docked: recordDocked,
  });
}

/**
 * Give DOCK the height Emacs told for every gate: the bordered composer's,
 * PIXELS, which its card takes (styles.css `#gate-dock`).
 */
export function setGateDockSlot(dock: HTMLElement, pixels: number): void {
  setDockHeight(dock, pixels);
  log.info("Emacs told the gate's height; the docked card takes it", {
    operation: "feed.gate-dock.slot",
    context: { pixels },
  });
}
