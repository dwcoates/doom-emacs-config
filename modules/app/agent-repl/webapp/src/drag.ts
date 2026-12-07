/**
 * drag — THE ONE drag-to-reorder gesture the webapp has, shared by every kind
 * of item it moves: in the rail, a workspace row among its repository's
 * subsections, a subsection among its repository's, a repository among the
 * repositories, and a waiting merge in its repository's Merge Queue; in the
 * feed, a waiting merge in a merge bubble's queue tab.
 *
 * THE ITEM ITSELF MOVES. Pressing an item's handle and moving past a small
 * threshold lifts it: a translucent copy follows the pointer, and the item
 * stays in the list as a dimmed slot that travels to wherever the drop would
 * land, so the items around it shift out of the way as the pointer passes
 * their middles. Releasing drops it where the slot stands; Escape (or a lost
 * pointer) puts it back where it started. Near the top or bottom edge of the
 * region the item scrolls in (`DragSpec.scroller`), when it names one, the
 * region follows the pointer.
 *
 * LISTS NEST. A list may stand inside another's items (a subsection's rows
 * inside its repository's list, a row's children inside the row), so each list
 * answers the ZONE it claims, a span of the page (`DragSpec.zoneOf`: a
 * subsection's rows claim the whole subsection, its header included; a row's
 * children claim the middle of the row's line down to its last child), and the
 * pointer lands in the innermost zone it is over.
 * A list may name a TARGET (`DragSpec.targetOf`) that wears
 * `DROP_TARGET_CLASS` while the slot stands in it, so a row dragged over a
 * subsection lights the subsection it would join.
 *
 * A DROP INTO WHAT SHOWS NONE OF ITS ITEMS IS TOLD APART (owner request,
 * 2026-11-18). Over a folded or empty subsection the slot stands in a rows
 * list that is hidden or was empty, so the slot alone cannot say whether the
 * item goes inside the target or beside it. A target the spec calls unseen
 * inside (`DragSpec.intoUnseen`) also wears `DROP_INTO_CLASS`, and the copy
 * following the pointer wears `DRAG_GHOST_INTO_CLASS`, which the stylesheet
 * draws as the copy tucking in one indent step, smaller and fainter.
 *
 * THE DRAWING IS HELD FROM THE MOMENT THE ITEM LIFTS (`DragHost.hold`, the
 * shared `hold.ts`), because a push redraws what the item was drawn in, and
 * the slot with it. A drop that changes nothing, or a cancelled drag, lets the
 * hold go; a drop that changes something hands the hold to the request it
 * sends.
 *
 * A LIFTED BOX IS NEVER KEPT BY THE NEXT DRAW. The drag moves elements inside
 * drawn sections, so their DOM no longer matches the wire it was drawn from.
 * Lifting marks every box the item may move through (`DragSpec.boxes`,
 * `REARRANGED_ATTRIBUTE`: a nested row going top-level in its own
 * repository's section moves through two) and the roster drawer redraws a
 * marked box from its wire whatever the push says, so a refused or cancelled
 * drag can never leave a rearranged section on screen.
 *
 * A DRAG SELECTS NO TEXT. While the page's root wears `DRAGGING_CLASS` the
 * stylesheet makes nothing selectable, so WebKit cannot sweep a selection
 * across the rows the item passes, whether the pointer or the edge scroll
 * moves under the press; lifting clears what the press selected before the
 * threshold. No event the drag could cancel covers every path WebKit extends
 * a selection on, so it is the stylesheet that stops it.
 *
 * A DRAG IS NOT A CLICK. The click a browser fires after the release would
 * select the row, fold the section or jump to the workspace under the
 * pointer, so the first click
 * after a drag is swallowed. It is forgotten at the next press, so a release
 * that fires no click cannot swallow a later, real one. The guard belongs to
 * the WINDOW the drag happens in and stands only until it has done its one
 * job (`swallowTheNextClick`).
 */
import { queryAll, windowOf } from "./dom.js";
import { nextFrame } from "./frame.js";
import type { DrawingHold } from "./hold.js";
import { createLogger } from "./log.js";
import { dragEdgeScroll } from "./scroll.js";

const log = createLogger("webapp.drag");

/** How far the pointer moves, in px, before a press becomes a drag. */
export const DRAG_THRESHOLD_PX = 4;

/** How close to the scroller's edge, in px, the pointer scrolls it. */
export const DRAG_SCROLL_EDGE_PX = 28;

/** The class the lifted item's slot wears while it travels. */
export const DRAG_SLOT_CLASS = "drag-slot";

/** The class of the copy that follows the pointer. */
export const DRAG_GHOST_CLASS = "drag-ghost";

/** The class the page's root wears while a drag is in progress. */
export const DRAGGING_CLASS = "dragging";

/** The class a list's target wears while the slot stands in that list; see the file comment. */
export const DROP_TARGET_CLASS = "drop-target";

/** The class a lit target wears when its items are not shown; see the file comment. */
export const DROP_INTO_CLASS = "drop-into";

/** The class the copy wears while its target shows none of its items; see the file comment. */
export const DRAG_GHOST_INTO_CLASS = "drag-ghost-into";

/** The attribute a drawn box wears once a drag has rearranged it; see the file comment. */
export const REARRANGED_ATTRIBUTE = "data-rearranged";

/**
 * What a surface lends its drags: the hold on its drawing, and the layer the
 * copy that follows the pointer is drawn in, outside whatever the item
 * scrolls in. The sidebar's `ArrangeContext` is one.
 */
export interface DragHost {
  hold: Pick<DrawingHold<never>, "drag" | "cancel">;
  layer: HTMLElement;
}

/** A span of the page a list claims the pointer over, top to bottom; a `DOMRect` is one. */
export interface Zone {
  top: number;
  bottom: number;
}

/** One kind of draggable item, and what a drop of it asks for. */
export interface DragSpec {
  /** Which kind of item this is, for the records. */
  kind: string;
  /** The element that moves. */
  item: HTMLElement;
  /** The drawn boxes the drag may rearrange, which the next draw must not keep. At least one. */
  boxes: HTMLElement[];
  /** The region the item scrolls in, which follows the pointer near its edges; none follows when unsaid. */
  scroller?: HTMLElement;
  /** The lists the item may be dropped into, read when it lifts. */
  lists: () => HTMLElement[];
  /** LIST's items, in order: the elements the slot moves among. */
  itemsOf: (list: HTMLElement) => HTMLElement[];
  /**
   * Where in LIST the item stands once it is past every item: just before
   * the element answered, which is no item of LIST (a repository's first
   * subsection, below its loose rows); at the list's end when unsaid or
   * null. A drop there is still a drop after every item (`dropped`'s null).
   */
  endOf?: (list: HTMLElement) => HTMLElement | null;
  /** The span of the page LIST claims the pointer over; LIST's own box when unsaid. */
  zoneOf?: (list: HTMLElement) => Zone;
  /**
   * Dress GHOST, the copy of ITEM that follows the pointer, for a layout it
   * no longer stands in (a table row's columns); left as cloned when unsaid.
   */
  dressGhost?: (ghost: HTMLElement, item: HTMLElement) => void;
  /** What lights up while the slot stands in LIST; nothing when unsaid or null. */
  targetOf?: (list: HTMLElement) => HTMLElement | null;
  /**
   * Whether TARGET, a list's target (`targetOf`), shows none of the items a
   * drop would stand among, so the drop is drawn as going inside it; never
   * when unsaid. Read as the target lights.
   */
  intoUnseen?: (target: HTMLElement) => boolean;
  /**
   * The item was dropped into LIST just before BEFORE (null: after every
   * item there), somewhere other than where it started.
   */
  dropped: (list: HTMLElement, before: HTMLElement | null) => void;
}

/** Where an item stood in its list: its list and the item after it. */
interface Spot {
  list: HTMLElement;
  next: Node | null;
}

/**
 * Swallow the next click in WIN, the one a finished drag leaves behind,
 * unless a press comes first; see the file comment. THE GUARD STANDS ONLY
 * WHILE A CLICK IS OWED: the swallowed click or the next press takes it
 * down, so nothing is installed for the page's life that could outlive the
 * listeners it relies on.
 */
export function swallowTheNextClick(win: Window): void {
  const forget = (): void => {
    win.removeEventListener("click", swallow, true);
    win.removeEventListener("pointerdown", forget, true);
  };
  const swallow = (event: Event): void => {
    forget();
    event.preventDefault();
    event.stopPropagation();
  };
  win.addEventListener("click", swallow, true);
  win.addEventListener("pointerdown", forget, true);
}

/**
 * A press on SPEC's handle: watch the pointer until it lifts the item past
 * the threshold, or lets go first and the press stays an ordinary click.
 */
export function pressToDrag(arrange: DragHost, spec: DragSpec, down: PointerEvent): void {
  if (spec.boxes.length === 0) throw new Error(`invariant: a ${spec.kind} drag names the box it rearranges`);
  const win = windowOf(spec.item);
  const startX = down.clientX;
  const startY = down.clientY;
  let lifted: Lifted | null = null;

  const move = (event: PointerEvent): void => {
    if (event.pointerId !== down.pointerId) return;
    if (lifted === null) {
      if (Math.hypot(event.clientX - startX, event.clientY - startY) < DRAG_THRESHOLD_PX) return;
      lifted = lift(arrange, spec, down);
    }
    event.preventDefault();
    lifted.follow(event.clientX, event.clientY);
  };
  const end = (event: PointerEvent): void => {
    if (event.pointerId !== down.pointerId) return;
    stop();
    if (lifted === null) return;
    if (event.type === "pointerup") lifted.drop();
    else lifted.cancel("the pointer was lost");
  };
  const key = (event: KeyboardEvent): void => {
    if (event.key !== "Escape" || lifted === null) return;
    event.preventDefault();
    stop();
    lifted.cancel("Escape");
  };
  const stop = (): void => {
    win.removeEventListener("pointermove", move);
    win.removeEventListener("pointerup", end);
    win.removeEventListener("pointercancel", end);
    win.removeEventListener("keydown", key, true);
  };
  win.addEventListener("pointermove", move);
  win.addEventListener("pointerup", end);
  win.addEventListener("pointercancel", end);
  win.addEventListener("keydown", key, true);
}

/** A lifted item: it follows the pointer until it is dropped or cancelled. */
interface Lifted {
  follow(x: number, y: number): void;
  drop(): void;
  cancel(why: string): void;
}

/** Lift SPEC's item: hold the drawing, mark its box, draw the copy, turn the item into its slot. */
function lift(arrange: DragHost, spec: DragSpec, down: PointerEvent): Lifted {
  const { item } = spec;
  const parent = item.parentElement;
  if (parent === null) throw new Error(`invariant: a ${spec.kind} item is lifted from a list`);
  const origin: Spot = { list: parent, next: item.nextSibling };
  const lists = spec.lists();
  if (!lists.includes(parent)) throw new Error(`invariant: a ${spec.kind} item's own list is one it may be dropped into`);
  arrange.hold.drag();
  for (const box of spec.boxes) box.setAttribute(REARRANGED_ATTRIBUTE, "true");
  // WHAT THE PRESS SELECTED BEFORE THE THRESHOLD goes; DRAGGING_CLASS keeps more from coming (file comment).
  item.ownerDocument.getSelection()?.removeAllRanges();
  log.debug("lifted an item to drag it", { operation: "drag.lift", context: { kind: spec.kind } });

  const rect = item.getBoundingClientRect();
  const ghost = item.cloneNode(true) as HTMLElement;
  ghost.classList.add(DRAG_GHOST_CLASS);
  // THE COPY IS NO ROW: whatever finds rows by their hook finds the item once.
  for (const hooked of [ghost, ...queryAll(ghost, "[data-roster-row]")]) hooked.removeAttribute("data-roster-row");
  ghost.style.width = `${rect.width}px`;
  spec.dressGhost?.(ghost, item);
  const grabX = down.clientX - rect.left;
  const grabY = down.clientY - rect.top;
  arrange.layer.appendChild(ghost);
  item.classList.add(DRAG_SLOT_CLASS);
  arrange.layer.ownerDocument.documentElement.classList.add(DRAGGING_CLASS);

  const { scroller } = spec;
  let pointerY = down.clientY;
  /** Whether a frame is already asked for the edge scroll, and whether the drag still stands. */
  let scrolling = false;
  let lifting = true;
  const scroll = (): void => {
    scrolling = false;
    if (!lifting || scroller === undefined) return;
    const box = scroller.getBoundingClientRect();
    const step =
      pointerY < box.top + DRAG_SCROLL_EDGE_PX ? -8 : pointerY > box.bottom - DRAG_SCROLL_EDGE_PX ? 8 : 0;
    if (step === 0) return;
    dragEdgeScroll(scroller, step);
    place(pointerY);
    scrolling = true;
    nextFrame(scroll);
  };

  const zoneOf = spec.zoneOf ?? ((list: HTMLElement) => list.getBoundingClientRect());
  let lit: HTMLElement | null = null;
  /** Light TARGET, and nothing else, as where the item would land; null lights nothing. */
  const mark = (target: HTMLElement | null): void => {
    if (target === lit) return;
    lit?.classList.remove(DROP_TARGET_CLASS, DROP_INTO_CLASS);
    const into = target !== null && (spec.intoUnseen?.(target) ?? false);
    target?.classList.add(DROP_TARGET_CLASS);
    target?.classList.toggle(DROP_INTO_CLASS, into);
    ghost.classList.toggle(DRAG_GHOST_INTO_CLASS, into);
    lit = target;
  };
  const light = (list: HTMLElement): void => mark(spec.targetOf?.(list) ?? null);

  const place = (y: number): void => {
    const list = listAt(lists, y, zoneOf);
    light(list);
    const items = spec.itemsOf(list).filter((other) => other !== item);
    const before = items.find((other) => {
      const box = other.getBoundingClientRect();
      return y < box.top + box.height / 2;
    });
    const end = before === undefined ? (spec.endOf?.(list) ?? null) : null;
    const reference = before ?? end;
    const unmoved = item.parentElement === list && nextItem(spec, list, item) === (before ?? null) && (end === null || item.nextElementSibling === end);
    if (unmoved) return;
    list.insertBefore(item, reference);
  };

  const finish = (): void => {
    lifting = false;
    mark(null);
    ghost.remove();
    item.classList.remove(DRAG_SLOT_CLASS);
    arrange.layer.ownerDocument.documentElement.classList.remove(DRAGGING_CLASS);
    swallowTheNextClick(windowOf(item));
  };

  const follow = (x: number, y: number): void => {
    pointerY = y;
    ghost.style.left = `${x - grabX}px`;
    ghost.style.top = `${y - grabY}px`;
    place(y);
    if (!scrolling && scroller !== undefined) {
      scrolling = true;
      nextFrame(scroll);
    }
  };
  follow(down.clientX, down.clientY);

  return {
    follow,
    drop(): void {
      finish();
      const list = item.parentElement;
      if (list === null) throw new Error(`invariant: a dropped ${spec.kind} item is still in a list`);
      const before = nextItem(spec, list, item);
      if (list === origin.list && before === nextItemFrom(spec, list, origin.next)) {
        log.debug("an item was dropped where it started", { operation: "drag.unmoved", context: { kind: spec.kind } });
        arrange.hold.cancel();
        return;
      }
      log.info("dropped an item in a new place", { operation: "drag.drop", context: { kind: spec.kind } });
      spec.dropped(list, before);
    },
    cancel(why: string): void {
      finish();
      origin.list.insertBefore(item, origin.next);
      log.info("a drag was cancelled; the item is back where it started", {
        operation: "drag.cancel",
        context: { kind: spec.kind, why },
      });
      arrange.hold.cancel();
    },
  };
}

/**
 * The list the pointer at Y lands in: of the lists whose zone holds Y, the
 * innermost (the smallest zone), so a subsection inside its repository's
 * list wins over it; else the one whose zone is nearest, the earlier list on
 * a tie.
 */
export function listAt(lists: HTMLElement[], y: number, zoneOf: (list: HTMLElement) => Zone): HTMLElement {
  let best = lists[0];
  let bestDistance = Infinity;
  let bestHeight = Infinity;
  for (const list of lists) {
    const box = zoneOf(list);
    const height = box.bottom - box.top;
    const distance = y < box.top ? box.top - y : y > box.bottom ? y - box.bottom : 0;
    const inner = distance === 0 && bestDistance === 0 && height < bestHeight;
    if (distance < bestDistance || inner) {
      best = list;
      bestDistance = distance;
      bestHeight = height;
    }
  }
  if (best === undefined) throw new Error("invariant: a drag has at least its own list to land in");
  return best;
}

/** The item after ITEM in LIST, null when it is the last. */
function nextItem(spec: DragSpec, list: HTMLElement, item: HTMLElement): HTMLElement | null {
  const items = spec.itemsOf(list);
  return items[items.indexOf(item) + 1] ?? null;
}

/** The first item of LIST at or after NODE, null when there is none. */
function nextItemFrom(spec: DragSpec, list: HTMLElement, node: Node | null): HTMLElement | null {
  const items = spec.itemsOf(list);
  for (let at: Node | null = node; at !== null; at = at.nextSibling) {
    if (items.includes(at as HTMLElement)) return at as HTMLElement;
  }
  return null;
}
