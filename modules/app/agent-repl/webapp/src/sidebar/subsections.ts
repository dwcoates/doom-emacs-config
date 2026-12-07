/**
 * subsections — a repository's subsections as a drag sees them, the "+" that
 * adds one, and the drags that arrange the repository grouping.
 *
 * A SUBSECTION IS A SPACE INSIDE ONE REPOSITORY'S SPACE: its lead is a child
 * of the repository's lead, and its members are its lead's children
 * (frontend.v1.RosterOpenRow.space). Its header is drawn by the one drawer's
 * header decoration (`space-header.ts`); this module holds what a drag reads
 * off the drawing: each rows list a row may stand in (`Bucket`), a
 * subsection's box and header classes, and the drags themselves. A workspace
 * is put in a subsection, or the one-shots space, by dragging its row there,
 * and the Emacs tab bar follows (`arrange.ts`). The merge queue's space is no
 * destination: its members are the queue's.
 *
 * A ONE-SHOT IS FILED LIKE ANY OTHER WORKSPACE (owner request, 2026-11-03):
 * a drag places it without touching the mark.
 *
 * WHAT DRAGS. In the open workspaces' repository spaces only, which are the
 * ones whose order the tab bar walks:
 *
 *   - a nested row, with its own descendants (`childDrag`): among its
 *     parent's children it reorders the siblings; over the middle of another
 *     row's line it becomes that row's child; anywhere among its own
 *     repository's members and subsections it leaves its parent and stands
 *     there, a member of that space;
 *   - a member row's whole family among its own repository's lists: the
 *     repository's own list, where it may stand just above the FIRST
 *     subsection (the end of the repository's own rows), and each
 *     subsection's rows. Over a subsection (its header or its rows) it
 *     lands in that subsection, which lights up (`DROP_TARGET_CLASS`) while it
 *     would. A folded or empty subsection shows none of its rows, so over one
 *     the drag also draws the row going inside it (`DragSpec.intoUnseen`,
 *     `drag.ts`). Over the middle of another row's line it lands among that
 *     row's children, and the row lights up the same way: the drop makes the
 *     dragged workspace that row's child (`nest.ts`). The line's top and
 *     bottom quarters still place it before or after the row, as a drop
 *     between rows does;
 *   - a subsection the user made, by its header, among its repository's
 *     subsections. The one-shots and merge queue spaces stand where the
 *     daemon draws them;
 *
 * A REPOSITORY ALWAYS DRAWS ITS OWN ROWS ABOVE ALL ITS SUBSECTIONS
 * (agentrepl.v1.ArrangeSidebar), so a drop that would break that is still
 * SENT, and the daemon's refusal (`rows_before_subsections`) is drawn as any
 * other refusal is: a subsection dropped above a row, or a row dropped just
 * above any subsection but the first. A row dropped below the repository's
 * last subsection asks for the end of its own list, which is the end of its
 * rows, above every subsection.
 *   - a repository block (a parent's children of one other repository), by
 *     its divider, among that parent's blocks only, always after the parent's
 *     own-repository children; the rows inside it move with it;
 *   - a repository, by its header, among the repositories.
 *
 * A row of the merge queue's space does not drag: the queue's own order is
 * arranged in the Merge Queue section.
 *
 * ONE LISTENER FOR EVERY DRAG (`installArrangeDrag`). A push redraws only the
 * rows and spaces it changed, so a handle drawn by an earlier push may stand
 * beside one drawn by this push. The drag is found from the press's target at
 * the moment of the press, through the DOM's own attributes, so whatever the
 * drawer kept or redrew is draggable the same way.
 *
 * THE NAME IS ASKED IN A POPUP that outlives every push: it lives in the
 * rail's layer (`ArrangeContext.layer`), not in a drawing a push replaces,
 * so a status change elsewhere cannot throw away what is being typed.
 */
import { FOLDED_CLASS } from "./folded-class.js";
import { CONTROL_SELECTOR, type Control } from "../control.js";
import type { RepositoryRef, WorkspaceRef } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { childrenMatching, queryAll } from "../dom.js";
import { EMPTY_SUBSECTION_ATTRIBUTE, OPEN_REGION_CLASS } from "./band-fit.js";
import { sendArrangement, type ArrangeChange } from "./arrange.js";
import { openNamePopup } from "./name-popup.js";
import { drawAddControl } from "./add-control.js";
import type { SidebarContext } from "./context.js";
import { pressToDrag, type DragSpec, type Zone } from "../drag.js";
import { sendNest, sendUnnest } from "./nest.js";
import {
  KIDS_CLASS,
  kidsBoxOf,
  REPOSITORY_BLOCK_ATTRIBUTE,
  REPOSITORY_BLOCK_CLASS,
  REPOSITORY_DIVIDER_CLASS,
} from "./row.js";

/** The class of one subsection-kind space's box: a subsection, the one-shots or the merge queue's space. */
export const SUBSECTION_CLASS = "sb-subsection";

/** The class of a subsection-kind space's header: a subsection's drag handle. */
export const SUBSECTION_HEAD_CLASS = "sb-subsection-head";

/**
 * The attribute a space's box and header name its kind on (`space-header.ts`):
 * `repository`, `subsection`, `one-shots` or `merge-queue`.
 */
export const SPACE_KIND_ATTRIBUTE = "data-space-kind";

/** The merge queue's space, whose rows do not drag. */
const MERGE_QUEUE_SPACE_SELECTOR = `.sb-subsection[${SPACE_KIND_ATTRIBUTE}="merge-queue"]`;

/** The attribute a rows list states its subsection on; empty for the section's own. */
export const BUCKET_ATTRIBUTE = "data-subsection";

/** Every rows list a top-level row may stand in: the section's own and each subsection's. */
export const BUCKET_LIST_SELECTOR = `.rows[${BUCKET_ATTRIBUTE}]`;

/**
 * Which list of a repository's space a rows list or subsection element is:
 * the repository's own (`none`), or a subsection's or the one-shots space's,
 * by its key (`named`).
 */
export type Bucket = { case: "none" } | { case: "named"; id: string };

/** Stamp BUCKET on ELEMENT, a rows list or subsection, as `bucketOf` reads it. */
export function stampBucket(element: HTMLElement, bucket: Bucket): void {
  switch (bucket.case) {
    case "none":
      element.setAttribute(BUCKET_ATTRIBUTE, "");
      return;
    case "named":
      element.setAttribute(BUCKET_ATTRIBUTE, bucket.id);
      return;
  }
}

/** The bucket ELEMENT, a rows list or subsection, was stamped with (`stampBucket`). */
export function bucketOf(element: HTMLElement): Bucket {
  const id = element.getAttribute(BUCKET_ATTRIBUTE);
  if (id === null) throw new Error("invariant: a drop list states its subsection");
  return id === "" ? { case: "none" } : { case: "named", id };
}

/** Whether ELEMENT is stamped with a bucket: a rows list a row may stand in, or a subsection. */
function isBucketed(element: Element | null): boolean {
  return element !== null && element.hasAttribute(BUCKET_ATTRIBUTE);
}

/** Whether A and B are the same bucket. */
export function sameBucket(a: Bucket, b: Bucket): boolean {
  return a.case === b.case && (a.case !== "named" || (b.case === "named" && a.id === b.id));
}

/** The attribute a repository section states its repository's id on. */
export const REPOSITORY_ATTRIBUTE = "data-repository";

/** The class of a subsection's name. */
export const SUBSECTION_LABEL_CLASS = "sb-subsection-label";

/**
 * The "+" in a repository section's header: it asks for a name and adds a
 * subsection at the bottom of the repository's section.
 */
export function drawCreateSubsectionControl(repository: RepositoryRef, sc: SidebarContext): Control {
  const button: Control = drawAddControl({
    attribute: ["data-subsection-create", repository.id],
    title: `new subsection in ${repository.dir}`,
    ownsClick: true,
    onClick: () =>
      openNamePopup(sc, button, {
        subject: "subsection",
        placeholder: "new subsection name",
        value: "",
        submitLabel: "Add",
        send: (name, control) => sendArrangement(sc, control, { case: "createSubsection", value: { repository, name } }),
      }),
  });
  return button;
}

/** The refs a drop names, read from the roster last drawn. */
export interface ArrangeRefs {
  /** The workspace whose row is drawn with ID. */
  workspace(id: string): WorkspaceRef;
  /** The repository whose section is drawn with ID. */
  repository(id: string): RepositoryRef;
}

/**
 * Make every repository, subsection and top-level row the open workspaces'
 * grouping draws under ROOT draggable, through one listener on ROOT; see the
 * file comment. Answers the listener's teardown.
 */
export function installArrangeDrag(sc: SidebarContext, root: HTMLElement, refs: ArrangeRefs): () => void {
  const press = (event: PointerEvent): void => {
    if (event.button !== 0 || !event.isPrimary) return;
    const target = event.target as Element | null;
    if (target === null) return;
    // A CONTROL KEEPS ITS OWN PRESS: the row's menu, a header's "+", a
    // delete button and a text field are not grips.
    if (target.closest(`${CONTROL_SELECTOR}, button, input, textarea, select, a`) !== null) return;
    if (target.closest(`.${OPEN_REGION_CLASS}`) === null) return;
    const spec =
      subsectionDrag(sc, target) ??
      repositoryBlockDrag(sc, target, refs) ??
      rowDrag(sc, target, refs) ??
      repositoryDrag(sc, target, refs);
    if (spec !== null) pressToDrag(sc.arrange, spec, event);
  };
  root.addEventListener("pointerdown", press);
  return () => root.removeEventListener("pointerdown", press);
}

/**
 * A press on a subsection's header drags it among its repository's
 * subsections alone (`subsectionItems`): above another it stands just before
 * that one, below them all at the bottom. A REPOSITORY'S LOOSE ROWS STAND
 * ABOVE ALL ITS SUBSECTIONS (wsm.Walk), so it is never offered a place among
 * them; the daemon refuses one asked for anyway (rows_before_subsections).
 */
function subsectionDrag(sc: SidebarContext, target: Element): DragSpec | null {
  const head = target.closest<HTMLElement>(`.${SUBSECTION_HEAD_CLASS}`);
  if (head === null) return null;
  const sub = head.parentElement;
  const list = sub?.parentElement ?? null;
  const section = sub?.closest<HTMLElement>(`[${REPOSITORY_ATTRIBUTE}]`) ?? null;
  if (sub === null || list === null || section === null) {
    throw new Error("invariant: a subsection's header sits in its subsection, in its repository's list");
  }
  // THE ONE-SHOTS AND MERGE QUEUE SPACES STAND WHERE THE DAEMON DRAWS THEM,
  // last; only a subsection the user made is moved.
  if (sub.getAttribute(SPACE_KIND_ATTRIBUTE) !== "subsection") return null;
  const bucket = bucketOf(sub);
  if (bucket.case !== "named") throw new Error("invariant: a subsection the user made is a named one");
  return {
    kind: "subsection",
    item: sub,
    boxes: [section],
    scroller: openRegion(section),
    lists: () => [list],
    itemsOf: subsectionItems,
    dropped: (_l, before) =>
      void sendArrangement(sc, sc.arrange.status, {
        case: "moveSubsection",
        value: {
          subsection: { id: bucket.id },
          to: before === null ? { case: "end", value: {} } : { case: "before", value: { id: namedId(before) } },
        },
      }),
  };
}

/**
 * A press on a top-level row's line drags it among its repository's lists:
 * the section's list (its rows in no subsection, then its subsections), each
 * subsection's rows, the subsection it is over lit as the one it joins, and
 * every other row's children (`nestLists`), the row it is over lit as the
 * parent it joins. A press on a NESTED row drags that row alone among its
 * parent's children (`childDrag`).
 */
function rowDrag(sc: SidebarContext, target: Element, refs: ArrangeRefs): DragSpec | null {
  const line = target.closest<HTMLElement>(".row");
  const pressed = line?.parentElement ?? null;
  if (pressed === null || !pressed.hasAttribute("data-roster-row")) return null;
  if (pressed.closest(MERGE_QUEUE_SPACE_SELECTOR) !== null) return null;
  if (!isBucketed(pressed.parentElement)) return childDrag(sc, pressed, refs);
  const row = pressed;
  const section = row.closest<HTMLElement>(`[${REPOSITORY_ATTRIBUTE}]`);
  if (section === null) throw new Error("invariant: a bucketed row sits in its repository's section");
  const workspace = refs.workspace(rowId(row));
  return {
    kind: "workspace",
    item: row,
    boxes: [section],
    scroller: openRegion(section),
    lists: () => [...queryAll<HTMLElement>(section, BUCKET_LIST_SELECTOR), ...nestLists(section, row)],
    itemsOf: (l) => (isNestList(l) ? nestItems(l) : looseRowItems(l)),
    endOf: (l) => (isNestList(l) ? null : firstSubsection(l)),
    zoneOf: (l) => (isNestList(l) ? nestZone(l, row) : (subsectionOf(l) ?? l).getBoundingClientRect()),
    targetOf: (l) => (isNestList(l) ? nestParent(l) : subsectionOf(l)),
    intoUnseen: (target) => !isNestTarget(target) && showsNoRows(target),
    dropped: (l, before) => {
      if (isNestList(l)) {
        void sendNest(sc, sc.arrange.status, workspace, refs.workspace(rowId(nestParent(l))));
        return;
      }
      void sendArrangement(sc, sc.arrange.status, placement(workspace, l, before, refs));
    },
  };
}

/**
 * THE ONE PLACEMENT A ROW DROPPED INTO A BUCKET'S LIST ASKS FOR, whether it
 * was top-level already (`rowDrag`) or is made top-level first (`childDrag`):
 * WORKSPACE into LIST's bucket, just before BEFORE (a row: a drop is offered
 * among a list's loose rows alone, `looseRowItems`), or after every row there
 * when BEFORE is null, which in a repository's own list is just above its
 * first subsection.
 */
export function placement(workspace: WorkspaceRef, list: HTMLElement, before: HTMLElement | null, refs: ArrangeRefs): ArrangeChange {
  const bucket = bucketOf(list);
  return {
    case: "placeWorkspace",
    value: {
      workspace,
      into: bucket.case === "none" ? { case: "noSubsection", value: {} } : { case: "subsection", value: { id: bucket.id } },
      at: before === null ? { case: "end", value: {} } : { case: "before", value: refs.workspace(rowId(before)) },
    },
  };
}

/**
 * A press on a NESTED row drags that row, with its own descendants, and
 * offers it three kinds of place (owner request, 2026-11-23):
 *
 *   - ITS OWN BOX, the parent's `.kids` or, for a child of another
 *     repository, that repository's block: a drop there reorders it among its
 *     siblings (agentrepl.v1.ArrangeMoveChild);
 *   - every other row's box of nested rows outside its own family and other
 *     than its parent's (`nestLists`): a drop there makes it that row's child
 *     (`sendNest`), as a top-level row's drop does;
 *   - the bucket lists of ITS OWN REPOSITORY's section (`ownBucketLists`): a
 *     drop there makes it top-level, standing where it was dropped
 *     (`sendUnnest`). A child of another repository than its section's goes
 *     top-level only in its own repository's section, so those are the lists
 *     it is offered, and that section is rearranged too.
 *
 * Its own box claims its own span, so over its siblings it reorders; a line's
 * middle half still nests, and anywhere outside the box (a top-level row's
 * line, a subsection) frees it from its parent.
 */
function childDrag(sc: SidebarContext, row: HTMLElement, refs: ArrangeRefs): DragSpec {
  const box = row.parentElement;
  if (box === null || !(box.classList.contains(KIDS_CLASS) || box.classList.contains(REPOSITORY_BLOCK_CLASS))) {
    throw new Error("invariant: a nested row stands in its parent's box of nested rows or in a repository block");
  }
  const section = row.closest<HTMLElement>(`[${REPOSITORY_ATTRIBUTE}]`);
  if (section === null) throw new Error("invariant: a nested row sits in its repository's section");
  // A NESTED ROW'S PARENT is a row, or, for a row in a block a space's lead
  // holds, that space's box, whose header is the lead's row.
  const parentRow = box.closest<HTMLElement>(`[data-roster-row], .${REPOSITORY_SPACE_BOX_CLASS}, .${SUBSECTION_CLASS}`);
  if (parentRow === null) throw new Error("invariant: a nested row's box sits in its parent's row or space");
  const parentKids = parentRow.hasAttribute("data-roster-row") ? kidsBoxOf(parentRow) : null;
  const home = ownSection(section, row);
  const workspace = refs.workspace(rowId(row));
  return {
    kind: "child",
    item: row,
    boxes: home === null || home === section ? [section] : [section, home],
    scroller: openRegion(section),
    lists: () => [
      box,
      ...nestLists(section, row).filter((kids) => kids !== parentKids),
      ...(home === null ? [] : queryAll<HTMLElement>(home, BUCKET_LIST_SELECTOR)),
    ],
    itemsOf: (l) =>
      l === box ? childrenMatching<HTMLElement>(l, "[data-roster-row]") : isNestList(l) ? nestItems(l) : looseRowItems(l),
    endOf: (l) => (l === box || isNestList(l) ? null : firstSubsection(l)),
    zoneOf: (l) =>
      l === box ? l.getBoundingClientRect() : isNestList(l) ? nestZone(l, row) : (subsectionOf(l) ?? l).getBoundingClientRect(),
    targetOf: (l) => (l === box ? null : isNestList(l) ? nestParent(l) : subsectionOf(l)),
    intoUnseen: (target) => !isNestTarget(target) && showsNoRows(target),
    dropped: (l, before) => {
      if (l === box) {
        void sendArrangement(sc, sc.arrange.status, {
          case: "moveChild",
          value: { workspace, to: before === null ? { case: "end", value: {} } : { case: "before", value: refs.workspace(rowId(before)) } },
        });
        return;
      }
      if (isNestList(l)) {
        void sendNest(sc, sc.arrange.status, workspace, refs.workspace(rowId(nestParent(l))));
        return;
      }
      void sendUnnest(sc, sc.arrange.status, workspace, placement(workspace, l, before, refs));
    },
  };
}

/**
 * The repository section a nested ROW drawn in SECTION would stand in at the
 * top level: its own repository's. A row in a repository block is of the
 * block's repository; any other nested row is of its section's, or of the
 * nearest enclosing block's. Null when that repository draws no section in
 * the Open grouping, so there is no top level to drop the row at.
 */
function ownSection(section: HTMLElement, row: HTMLElement): HTMLElement | null {
  const block = row.parentElement?.closest<HTMLElement>(`.${REPOSITORY_BLOCK_CLASS}`) ?? null;
  if (block === null) return section;
  const grouping = section.parentElement;
  if (grouping === null) throw new Error("invariant: a repository section sits in the grouping");
  const id = blockRepositoryId(block);
  return childrenMatching<HTMLElement>(grouping, `[${REPOSITORY_ATTRIBUTE}]`).find((other) => repositoryId(other) === id) ?? null;
}

/**
 * The lists a row ITEM dragged in SECTION nests through: the box of nested
 * rows of every other row there, outside ITEM's own family, made empty for a
 * row that has none (`kidsBoxOf`). An empty box draws nothing, and the drag
 * marks SECTION for a redraw from its wire (`REARRANGED_ATTRIBUTE`), so one
 * the drop did not fill never outlives the next push.
 */
function nestLists(section: HTMLElement, item: HTMLElement): HTMLElement[] {
  return queryAll<HTMLElement>(section, "[data-roster-row]")
    .filter((ws) => !item.contains(ws))
    .map(kidsBoxOf);
}

/** Whether LIST is a row's box of nested rows rather than a bucket's list. */
function isNestList(list: HTMLElement): boolean {
  return list.classList.contains(KIDS_CLASS);
}

/**
 * Whether TARGET, a row drag's lit target, is a row a drop would nest under
 * rather than a subsection. A nest drop's slot stands in the row's own box
 * of nested rows, under its line, so it is never drawn going inside unseen.
 */
function isNestTarget(target: HTMLElement): boolean {
  return target.hasAttribute("data-roster-row");
}

/** The row whose nested rows KIDS is: the parent a drop there joins. */
function nestParent(kids: HTMLElement): HTMLElement {
  const ws = kids.parentElement;
  if (ws === null || !ws.hasAttribute("data-roster-row")) throw new Error("invariant: a box of nested rows sits in its row");
  return ws;
}

/** A box of nested rows' entries, in order: its rows and its repository blocks. */
function nestItems(kids: HTMLElement): HTMLElement[] {
  return [...kids.children].filter(
    (el): el is HTMLElement => el.hasAttribute("data-roster-row") || el.classList.contains(REPOSITORY_BLOCK_CLASS),
  );
}

/**
 * The span KIDS claims while ITEM is dragged: the middle half of its row's
 * line, so the line's top and bottom quarters still place ITEM before or
 * after the row. ONCE ITEM STANDS THERE the span reaches down to ITEM's
 * slot: the slot's arrival below the line moves the rows above it when ITEM
 * came from above, and the pointer, now over the slot, still nests rather
 * than throwing the slot back out.
 */
function nestZone(kids: HTMLElement, item: HTMLElement): Zone {
  const line = childrenMatching<HTMLElement>(nestParent(kids), ".row")[0];
  if (line === undefined) throw new Error("invariant: a row draws its line");
  const box = line.getBoundingClientRect();
  const quarter = (box.bottom - box.top) / 4;
  const bottom = item.parentElement === kids ? item.getBoundingClientRect().bottom : box.bottom - quarter;
  return { top: box.top + quarter, bottom };
}

/**
 * A press on a repository block's divider drags the block among its parent's
 * blocks, as one unit (agentrepl.v1.ArrangeMoveRepositoryBlock). ITS ONE LIST
 * IS THE PARENT'S `.kids` BOX, and its items are only the blocks there, so a
 * block can stand before another block or after them all, and never among the
 * parent's own-repository children, which always come first; nor can it land
 * under another parent.
 */
function repositoryBlockDrag(sc: SidebarContext, target: Element, refs: ArrangeRefs): DragSpec | null {
  const divider = target.closest<HTMLElement>(`.${REPOSITORY_DIVIDER_CLASS}`);
  const block = divider?.parentElement ?? null;
  if (block === null || !block.classList.contains(REPOSITORY_BLOCK_CLASS)) return null;
  const kids = block.parentElement;
  const parentRow = kids?.parentElement ?? null;
  if (kids === null || parentRow === null) {
    throw new Error("invariant: a repository block sits in its parent row's family box");
  }
  const section = block.closest<HTMLElement>(`[${REPOSITORY_ATTRIBUTE}]`);
  if (section === null) throw new Error("invariant: a repository block sits in its repository's section");
  const parent = refs.workspace(parentRow.hasAttribute("data-roster-row") ? rowId(parentRow) : spaceLeadId(parentRow));
  const repository = refs.repository(blockRepositoryId(block));
  return {
    kind: "repository-block",
    item: block,
    boxes: [section],
    scroller: openRegion(section),
    lists: () => [kids],
    itemsOf: repositoryBlocks,
    dropped: (_l, before) =>
      void sendArrangement(sc, sc.arrange.status, {
        case: "moveRepositoryBlock",
        value: {
          parent,
          repository,
          to: before === null ? { case: "end", value: {} } : { case: "before", value: refs.repository(blockRepositoryId(before)) },
        },
      }),
  };
}

/** A family box's repository blocks, in order: the items a block drag moves among. */
export function repositoryBlocks(kids: HTMLElement): HTMLElement[] {
  return [...kids.children].filter((el): el is HTMLElement => el.classList.contains(REPOSITORY_BLOCK_CLASS));
}

/** The repository a drawn repository block is. */
function blockRepositoryId(block: HTMLElement): string {
  const id = block.getAttribute(REPOSITORY_BLOCK_ATTRIBUTE);
  if (id === null) throw new Error("invariant: a repository block states its repository");
  return id;
}

/**
 * A list's entries, in order: its top-level rows and, in a section's list,
 * its subsections.
 */
function entryItems(list: HTMLElement): HTMLElement[] {
  return [...list.children].filter(
    (el): el is HTMLElement => el.hasAttribute("data-roster-row") || el.classList.contains(SUBSECTION_CLASS),
  );
}

/**
 * The rows of bucket LIST a row is dropped among: A REPOSITORY DRAWS ITS
 * LOOSE ROWS BEFORE ALL ITS SUBSECTIONS (wsm.Walk), so a row in a
 * repository's own list stands among its loose rows alone, and past the last
 * of them it stands just above the first subsection (`firstSubsection`),
 * where its drop lands. A subsection's list holds rows alone.
 */
export function looseRowItems(list: HTMLElement): HTMLElement[] {
  return entryItems(list).filter((el) => !el.classList.contains(SUBSECTION_CLASS));
}

/** The subsections of a repository's own LIST, the entries a subsection is dropped among. */
export function subsectionItems(list: HTMLElement): HTMLElement[] {
  return entryItems(list).filter((el) => el.classList.contains(SUBSECTION_CLASS));
}

/** Bucket LIST's first subsection, where a row past its loose rows stands; null in a list holding none. */
export function firstSubsection(list: HTMLElement): HTMLElement | null {
  return subsectionItems(list)[0] ?? null;
}

/** The id of a named subsection ITEM, an entry a drop names as its anchor. */
function namedId(item: HTMLElement): string {
  const bucket = bucketOf(item);
  if (bucket.case !== "named") throw new Error("invariant: a drop's anchor subsection is a named one");
  return bucket.id;
}

/** Whether ITEM is a subsection rather than a row. */
function isSubsection(item: HTMLElement): boolean {
  return item.classList.contains(SUBSECTION_CLASS);
}

/** The subsection whose rows LIST is, null for the section's own list. */
function subsectionOf(list: HTMLElement): HTMLElement | null {
  if (bucketOf(list).case === "none") return null;
  const sub = list.parentElement;
  if (sub === null || !isSubsection(sub)) throw new Error("invariant: a subsection's rows list sits in its subsection");
  return sub;
}

/**
 * Whether subsection SUB shows none of its rows: folded, or drawn empty
 * (`EMPTY_SUBSECTION_ATTRIBUTE`), as the drag found it when it lifted.
 */
export function showsNoRows(sub: HTMLElement): boolean {
  if (!isSubsection(sub)) throw new Error("invariant: a row drag's target is a subsection");
  return sub.classList.contains(FOLDED_CLASS) || sub.hasAttribute(EMPTY_SUBSECTION_ATTRIBUTE);
}

/** A press on a repository section's header drags it among the repositories. */
function repositoryDrag(sc: SidebarContext, target: Element, refs: ArrangeRefs): DragSpec | null {
  const head = target.closest<HTMLElement>(".repo-head");
  const section = head?.parentElement ?? null;
  if (section === null || !section.hasAttribute(REPOSITORY_ATTRIBUTE)) return null;
  const list = section.parentElement;
  if (list === null) throw new Error("invariant: a repository section sits in the grouping");
  const repository = refs.repository(repositoryId(section));
  return {
    kind: "repository",
    item: section,
    boxes: [section],
    scroller: openRegion(section),
    lists: () => [list],
    itemsOf: (l) => [...l.children].filter((el): el is HTMLElement => el.hasAttribute(REPOSITORY_ATTRIBUTE)),
    dropped: (_l, before) =>
      void sendArrangement(sc, sc.arrange.status, {
        case: "moveRepository",
        value: {
          repository,
          to: before === null ? { case: "end", value: {} } : { case: "before", value: refs.repository(repositoryId(before)) },
        },
      }),
  };
}

/** The Open section's rows region SECTION scrolls in. */
function openRegion(section: HTMLElement): HTMLElement {
  const region = section.closest<HTMLElement>(`.${OPEN_REGION_CLASS}`);
  if (region === null) throw new Error("invariant: a repository section sits in the Open section's rows region");
  return region;
}

/** The class of a repository's space box (`space-header.ts`), beside `repo`. */
const REPOSITORY_SPACE_BOX_CLASS = "repo-section";

/**
 * The lead of a drawn space's box BOX, by its header (`data-space-lead`): the
 * parent of the rows its lead's repository blocks hold.
 */
function spaceLeadId(box: HTMLElement): string {
  if (!box.classList.contains(REPOSITORY_SPACE_BOX_CLASS) && !box.classList.contains(SUBSECTION_CLASS)) {
    throw new Error("invariant: a repository block sits in its parent row's family box or its space's rows");
  }
  const head = [...box.children].find((el) => el.hasAttribute("data-space-lead"));
  const id = head?.getAttribute("data-space-lead");
  if (id === undefined || id === null) throw new Error("invariant: a space's box draws its header, its lead's row");
  return id;
}

/** The workspace a drawn row is. */
function rowId(row: HTMLElement): string {
  const id = row.getAttribute("data-roster-row");
  if (id === null) throw new Error("invariant: a dragged row states its workspace");
  return id;
}

/** The repository a drawn section is. */
function repositoryId(section: HTMLElement): string {
  const id = section.getAttribute(REPOSITORY_ATTRIBUTE);
  if (id === null) throw new Error("invariant: a repository section states its repository");
  return id;
}
