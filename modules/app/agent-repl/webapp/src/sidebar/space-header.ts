/**
 * space-header — THE HEADER OF A SPACE, drawn in place of its lead's standard
 * row (frontend.v1.RosterOpenRow.space): the decoration the Open section's one
 * drawer (`roster.ts`) puts on a row that leads a space.
 *
 * A SPACE IS ITS LEAD'S ROW (owner rulings B3 and B14,
 * `docs/PLAN-sidebar-spaces-and-leads.md`). Its header draws the space's name,
 * never the lead's own name, status mark or when-column, and its members
 * stand in the rows list under it. TWO LOOKS, chosen by the space's kind:
 *
 *   - a repository's space looks as a repository section's header always
 *     has (`.repo.repo-section > .repo-head`): its name, the divergence hover,
 *     and the "+" that adds a subsection; its members stand at the rail's left
 *     edge, level with its subsections' headers;
 *   - a subsection, the one-shots space and the merge queue's space look as a
 *     subsection always has (`.sb-subsection > .sb-subsection-head`); their
 *     members stand one step in under the header, along a guide. Only a
 *     subsection the user made renames (a double-click on its name) and is
 *     removed (its ×); a workspace is filed into it or the one-shots space by
 *     a drag (`subsections.ts`). The merge queue's space files nothing: its
 *     members are the queue's, and a drag of a waiting one reorders the
 *     queue (`queue-space.ts`).
 *
 * EVERY HEADER IS ITS LEAD'S ROW IN WHAT IT DOES: it is drawn selected (the
 * selected row's highlight) while its lead is the selection, and its click is
 * a header's (`selectOrFold`): it selects its lead while the lead is not the
 * selection, and folds or unfolds the space only once it is. A header whose lead
 * takes a tab draws its number in a tab slot, as a row does.
 */
import { createControl } from "../control.js";
import type { RosterOpenRow, RosterRepoDivergence } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { childrenMatching } from "../dom.js";
import { guardMalformed } from "../rpc/guard.js";
import { requireCase, requireMessage, unreachableArm } from "../rpc/strict.js";
import { spaceFoldKey, type SidebarContext } from "./context.js";
import { isSubsectionKind, type RepositorySpace, type Space, type SpaceKind } from "./entries.js";
import { drawRosterFoldHides } from "./fold-hides.js";
import { markFoldControl, spaceFold, type SpaceFold } from "./fold.js";
import { FOLDED_CLASS } from "./folded-class.js";
import { FOLD_CONTROL_ATTRIBUTE } from "./view.js";
import { createLogger } from "../log.js";
import { openNamePopup } from "./name-popup.js";
import { sendArrangement } from "./arrange.js";
import {
  drawnHighlight,
  drawRosterFamily,
  drawRosterOpenRowRepositoryBlock,
  drawRosterRowCurrent,
  paintCurrent,
  rowInkToneOf,
  CURRENT_ATTRIBUTE,
  selectOrFold,
} from "./row.js";
import { selectWorkspace } from "./select-workspace.js";
import { SPACE_LEAD_ATTRIBUTE } from "./row-slots.js";
import {
  drawCreateSubsectionControl,
  REPOSITORY_ATTRIBUTE,
  SPACE_KIND_ATTRIBUTE,
  stampBucket,
  SUBSECTION_CLASS,
  SUBSECTION_HEAD_CLASS,
  SUBSECTION_LABEL_CLASS,
} from "./subsections.js";
import { drawSpaceCount } from "./space-count.js";
import { drawTabNumberSlot } from "./tab-numbers.js";
import { drawOneShotIcon } from "../status-mark.js";
import { decorateQueueHeader, installQueueDrag } from "./queue-space.js";

const log = createLogger("webapp.sidebar.space-header");

/** The class a repository's space box is drawn with, beside `repo` (`.repo.repo-section`). */
const REPOSITORY_SPACE_CLASS = "repo-section";

/** The class of a repository's header, the one every folding section box draws. */
const REPOSITORY_HEAD_CLASS = "repo-head";

/** The class of a repository header's label. */
const REPOSITORY_LABEL_CLASS = "sb-label";

/** The class of a space drawn inside a ring (`styles.css`): the one-shots and merge queue spaces. */
export const SPACE_RING_CLASS = "sb-space-ring";

/** The attribute a header's icon names its space's kind on. */
export const SPACE_ICON_ATTRIBUTE = "data-space-icon";

/** The attribute a header's label names the status tone class of its lead's name ink on (`styles.css`). */
export const HEADER_INK_ATTRIBUTE = "data-lead-ink";

/**
 * Ink LABEL, the name of a space's header, in the status tone its LEAD's row
 * (at PATH) draws its own name in (owner request, 2026-12-19): working red,
 * disconnected blue, an unviewed idle row's green, and so on. The tone stands
 * on the header while the space is folded too, and a lead whose name draws
 * the resting or viewed ink leaves the header's own ink. Answers whether it
 * changed the label.
 */
function paintLeadInk(label: HTMLElement, lead: RosterOpenRow, path: string): boolean {
  const tone = rowInkToneOf(requireMessage(lead.row, `${path}.row`), `${path}.row`);
  if (label.getAttribute(HEADER_INK_ATTRIBUTE) === (tone ?? null)) return false;
  if (tone === undefined) label.removeAttribute(HEADER_INK_ATTRIBUTE);
  else label.setAttribute(HEADER_INK_ATTRIBUTE, tone);
  return true;
}

/** One space as drawn: its box, its header (its lead's row), its header's label, and the rows list its members stand in. */
export interface DrawnSpace {
  element: HTMLElement;
  head: HTMLElement;
  label: HTMLElement;
  body: HTMLElement;
}

/** KIND's name, as `SPACE_KIND_ATTRIBUTE` states it. EVERY kind is named. */
export function spaceKindName(kind: { case: SpaceKind["case"] }): string {
  switch (kind.case) {
    case "repository":
      return "repository";
    case "subsection":
      return "subsection";
    case "oneShots":
      return "one-shots";
    case "mergeQueue":
      return "merge-queue";
    default: {
      const other: { case: string } = kind;
      return unreachableArm("RosterOpenRowSpace.kind", other.case);
    }
  }
}

/**
 * The repository label's hover: its primary branch against its upstream, as
 * the daemon last measured it. EVERY arm is named; unset is malformed.
 */
export function drawRosterRepoDivergence(u: RosterRepoDivergence, path: string): string {
  const arm = requireCase(u.state, `${path}.state`);
  switch (arm.case) {
    case "pending":
      return "ahead/behind not measured yet";
    case "counted":
      return `${arm.value.branch}: ${arm.value.ahead} ahead, ${arm.value.behind} behind ${arm.value.upstream}`;
    case "noUpstream":
      return `${arm.value.branch} tracks no upstream`;
    case "failed":
      return `ahead/behind unknown: ${arm.value.reason}`;
    default: {
      const other: { case: string } = arm;
      return unreachableArm(`${path}.state`, other.case);
    }
  }
}

/** Whether the header of LEAD (at PATH) takes a tab slot: every tab arm but `untabbed` does. */
export function headerTakesTab(lead: RosterOpenRow, path: string): boolean {
  const arm = requireCase(requireMessage(lead.tab, `${path}.tab`).tab, `${path}.tab.tab`);
  switch (arm.case) {
    case "numbered":
    case "folded":
    case "unnumbered":
      return true;
    case "untabbed":
      return false;
    default: {
      const other: { case: string } = arm;
      return unreachableArm(`${path}.tab.tab`, other.case);
    }
  }
}

/** Each drawn header's fold, the one its click asks while its lead is the selection; none for a space with no members. */
const headerFolds = new WeakMap<HTMLElement, SpaceFold | undefined>();

/**
 * Wire on HEAD, the header of SPACE's box BOX led by LEAD at PATH, the fold
 * LEAD carries: tracked on BOX and reported by HEAD as its fold control while
 * the space has members (`children_fold` set), and neither once it has none.
 * A kept header is wired again when its space gains its first member or
 * loses its last (`repaintSpaceHeader`).
 */
function wireHeaderFold(box: HTMLElement, head: HTMLElement, lead: RosterOpenRow, space: Space, sc: SidebarContext, path: string): void {
  if (lead.childrenFold === undefined) {
    head.removeAttribute(FOLD_CONTROL_ATTRIBUTE);
    head.removeAttribute("data-folded");
    box.classList.remove(FOLDED_CLASS);
    headerFolds.set(head, undefined);
    return;
  }
  const fold = spaceFold(box, sc, space.lead, lead.childrenFold, `${path}.children_fold`);
  markFoldControl(head, box);
  headerFolds.set(head, fold);
}

/**
 * Make HEAD, holding LABEL, the header of SPACE's box BOX, led by LEAD at
 * PATH: its lead's row (`SPACE_LEAD_ATTRIBUTE`), drawn selected while the lead
 * is, its tab slot when its lead takes a tab, its fold indicator, and the one
 * click rule (`selectOrFold`).
 */
function decorateHeader(
  box: HTMLElement,
  head: HTMLElement,
  label: HTMLElement,
  lead: RosterOpenRow,
  space: Space,
  sc: SidebarContext,
  path: string,
): void {
  head.setAttribute(SPACE_LEAD_ATTRIBUTE, space.lead.id);
  head.setAttribute(SPACE_KIND_ATTRIBUTE, spaceKindName(space.kind));
  const row = requireMessage(lead.row, `${path}.row`);
  const current = drawRosterRowCurrent(requireMessage(row.current, `${path}.row.current`), `${path}.row.current`);
  const highlighted = drawnHighlight(sc, space.lead, current);
  paintCurrent(head, highlighted);
  sc.selectionFade.apply(space.lead.id, head, highlighted);
  paintLeadInk(label, lead, path);
  if (headerTakesTab(lead, path)) head.prepend(drawTabNumberSlot());
  wireHeaderFold(box, head, lead, space, sc, path);
  // A CONTROL IN THE HEADER KEEPS ITS OWN CLICK: the "+" and the × stop
  // theirs, so the header's click is the header's alone. A drag from the
  // header is no click (`drag.ts` swallows the click a drag leaves).
  head.addEventListener("click", (event) =>
    selectOrFold({ drawn: head, box, control: head, sc, workspace: space.lead, fold: headerFolds.get(head), kind: "header", narrow: event.shiftKey }),
  );
  // A HEADER DRAWS NOTHING OF ITS LEAD'S FOLD INDICATOR (its strike reads the
  // box's folded class alone), but a malformed one still fails the draw.
  drawRosterFoldHides(lead.foldHides, `${path}.fold_hides`);
}

/**
 * The repository's space LEAD (at PATH) leads, SPACE: its box
 * (`.repo.repo-section`, naming its repository), its header (the label with
 * the divergence hover, the fold indicator and the new-subsection "+"), and
 * an empty rows list for its members, which stand at the rail's left edge.
 */
export function drawRepositorySpace(lead: RosterOpenRow, space: RepositorySpace, sc: SidebarContext, path: string): DrawnSpace {
  const repository = space.kind.repository;
  const drawn = drawRepositoryBox(space.name);
  const { element, head, label, body } = drawn;
  element.setAttribute("data-section", spaceFoldKey(space.lead.id));
  element.setAttribute(REPOSITORY_ATTRIBUTE, repository.id);
  label.title = drawRosterRepoDivergence(space.kind.divergence, `${path}.space.kind.repository.divergence`);
  decorateHeader(element, head, label, lead, space, sc, path);
  head.appendChild(drawCreateSubsectionControl(repository, sc));
  stampBucket(body, { case: "none" });
  return drawn;
}

/**
 * THE BOX A REPOSITORY IS DRAWN IN, whichever list draws it: the Open
 * section's repository space, or the Backlog's repository group
 * (`roster.ts`): `.repo.repo-section`, its header holding NAME as its label,
 * and an empty rows list. Whatever a list adds (its lead's gestures, its
 * "+", its keys) is added after.
 */
export function drawRepositoryBox(name: string): DrawnSpace {
  const element = document.createElement("div");
  element.className = `repo ${REPOSITORY_SPACE_CLASS}`;
  const head = document.createElement("div");
  head.className = REPOSITORY_HEAD_CLASS;
  const label = document.createElement("span");
  label.className = REPOSITORY_LABEL_CLASS;
  label.textContent = name;
  head.appendChild(label);
  const body = document.createElement("div");
  body.className = "rows";
  element.append(head, body);
  return { element, head, label, body };
}

/**
 * THE BOX A SUBSECTION IS DRAWN IN, whichever list draws it: the Open
 * section's subsection-kind space, or the Backlog's subsection group
 * (`roster.ts`): `.sb-subsection` naming KIND, its header holding NAME as
 * its label, then its COUNT when one is known and not 0
 * (`space-count.ts`), and an empty rows list. THE ONE-SHOTS SPACE IS RINGED,
 * AND ITS NAME LED BY THE ONE-SHOT MARK (owner ruling B22): a grey ring drawn
 * over the space, its header and its rows, which moves no row, and the glyph
 * a working one-shot's row draws.
 */
export function drawSubsectionBox(name: string, kind: SpaceKind["case"], count: number | undefined): DrawnSpace {
  const element = document.createElement("div");
  element.className = SUBSECTION_CLASS;
  element.setAttribute(SPACE_KIND_ATTRIBUTE, spaceKindName({ case: kind }));
  const head = document.createElement("div");
  head.className = SUBSECTION_HEAD_CLASS;
  const label = document.createElement("span");
  label.className = SUBSECTION_LABEL_CLASS;
  label.textContent = name;
  head.appendChild(label);
  const drawnCount = count === undefined ? null : drawSpaceCount(count);
  if (drawnCount !== null) label.after(drawnCount);
  if (kind === "oneShots") {
    element.classList.add(SPACE_RING_CLASS);
    const icon = drawOneShotIcon();
    icon.setAttribute(SPACE_ICON_ATTRIBUTE, "one-shots");
    label.before(icon);
  }
  const body = document.createElement("div");
  body.className = "rows";
  element.append(head, body);
  return { element, head, label, body };
}

/**
 * The subsection-kind space LEAD (at PATH) leads, SPACE: its box
 * (`.sb-subsection`), its header (the name, the fold indicator and, for a
 * subsection the user made, the rename and the ×), and an empty rows list for
 * its members, which stand one step in under the header along a guide. A
 * subsection and the one-shots space are a drag's destination, named by their
 * key (`stampBucket`); the merge queue's space is none.
 */
export function drawSubsectionSpace(lead: RosterOpenRow, space: Space, sc: SidebarContext, path: string): DrawnSpace {
  if (!isSubsectionKind(space.kind)) throw new Error(`invariant: ${path} is drawn as a subsection though it is a repository's space`);
  const kind = space.kind;
  const hidden = kind.case === "subsection" || kind.case === "oneShots" ? kind.hidden : undefined;
  const { element, head, label, body } = drawSubsectionBox(space.name, kind.case, hidden);
  if (kind.case === "subsection" || kind.case === "oneShots") {
    stampBucket(element, { case: "named", id: kind.id });
    stampBucket(body, { case: "named", id: kind.id });
  }
  if (kind.case === "subsection") decorateNamedSubsection(head, label, kind.id, space.name, sc);
  // THE MERGE QUEUE'S HEADER CARRIES ITS QUEUE (`queue-space.ts`): the glyph
  // that pauses it, the paused look and when its last merge landed; a press
  // on a waiting member drags it in the real queue.
  if (kind.case === "mergeQueue") {
    element.classList.add(SPACE_RING_CLASS);
    decorateQueueHeader(element, label, kind.header, sc, `${path}.space.kind.merge_queue`);
    installQueueDrag(element, body, sc);
  }
  decorateHeader(element, head, label, lead, space, sc, path);
  return { element, head, label, body };
}

/**
 * The gestures a subsection the user made adds to its header: a double-click
 * on LABEL, its name NAME, renames subsection ID, and a × removes it, its
 * workspaces returning to the repository.
 */
function decorateNamedSubsection(head: HTMLElement, label: HTMLElement, id: string, name: string, sc: SidebarContext): void {
  label.title = "double-click to rename";
  label.addEventListener("dblclick", (event) => {
    event.preventDefault();
    openNamePopup(sc, label, {
      subject: "subsection",
      placeholder: "subsection name",
      value: name,
      submitLabel: "Rename",
      send: (newName, control) =>
        sendArrangement(sc, control, { case: "renameSubsection", value: { subsection: { id }, name: newName } }),
    });
  });
  const remove = createControl();
  remove.className = "sb-subsection-delete";
  remove.setAttribute("data-subsection-delete", id);
  remove.textContent = "×";
  remove.title = "remove this subsection; its workspaces return to the repository";
  remove.addEventListener("click", (event) => {
    event.preventDefault();
    event.stopPropagation();
    void sendArrangement(sc, sc.arrange.status, { case: "deleteSubsection", value: { subsection: { id } } });
  });
  head.appendChild(remove);
}

/**
 * Draw LEAD's repository blocks (at PATH), its workspaces of other
 * repositories, each a divider over its rows, for the space's rows list to
 * hold after its members (frontend.v1.RosterOpenRow.repository_blocks). A
 * divider's name selects its repository's lead.
 */
export function drawSpaceBlocks(lead: RosterOpenRow, sc: SidebarContext, path: string): HTMLElement[] {
  return lead.repositoryBlocks.map((block, b) =>
    drawRosterOpenRowRepositoryBlock(
      block,
      `${path}.repositoryBlocks[${b}]`,
      (child, childPath) => drawRosterFamily(child, sc, childPath),
      (label, main) => void guardMalformed(sc.ctx, "sidebar.repo-divider.select", selectWorkspace(label, sc, main)),
    ),
  );
}

/** The header of a drawn space's box ELEMENT, at PATH: its one `SPACE_LEAD_ATTRIBUTE` child. */
export function spaceHeadOf(element: HTMLElement, path: string): HTMLElement {
  const heads = childrenMatching<HTMLElement>(element, `[${SPACE_LEAD_ATTRIBUTE}]`);
  if (heads.length !== 1) throw new Error(`invariant: ${path}'s space is drawn with ${heads.length} headers, not one`);
  return heads[0];
}

/**
 * Repaint on the drawn space ELEMENT what a push that changed only rows
 * changes on its header: whether its lead is drawn as the selection, whether
 * it is a fold control, and its lead's status ink, in place. A drawn header naming another
 * lead than LEAD's is a broken invariant: a space whose lead changed is drawn
 * anew, never patched. Answers how many of them it changed.
 */
export function repaintSpaceHeader(element: HTMLElement, lead: RosterOpenRow, space: Space, sc: SidebarContext, path: string): number {
  const head = spaceHeadOf(element, path);
  if (head.getAttribute(SPACE_LEAD_ATTRIBUTE) !== space.lead.id) {
    log.error("a kept space's header names another lead than its wire's", {
      operation: "sidebar.space.repaint",
      context: { drawn: head.getAttribute(SPACE_LEAD_ATTRIBUTE), wire: space.lead.id, path },
    });
    throw new Error(`invariant: ${path}'s header is drawn for another lead`);
  }
  const label = childrenMatching<HTMLElement>(head, `.${REPOSITORY_LABEL_CLASS}, .${SUBSECTION_LABEL_CLASS}`)[0];
  if (label === undefined) throw new Error(`invariant: ${path}'s header is drawn with no label`);
  const row = requireMessage(lead.row, `${path}.row`);
  const current = drawnHighlight(sc, space.lead, drawRosterRowCurrent(requireMessage(row.current, `${path}.row.current`), `${path}.row.current`));
  let repainted = 0;
  // A SPACE GAINS ITS FIRST MEMBER OR LOSES ITS LAST WITHOUT BEING DRAWN
  // ANEW (`roster.ts`'s `sameButRows`): its header takes or drops its fold.
  if ((lead.childrenFold !== undefined) !== head.hasAttribute(FOLD_CONTROL_ATTRIBUTE)) {
    wireHeaderFold(element, head, lead, space, sc, path);
    repainted += 1;
  }
  if (head.hasAttribute(CURRENT_ATTRIBUTE) !== current) {
    paintCurrent(head, current);
    sc.selectionFade.apply(space.lead.id, head, current);
    repainted += 1;
  }
  drawRosterFoldHides(lead.foldHides, `${path}.fold_hides`);
  if (paintLeadInk(label, lead, path)) repainted += 1;
  return repainted;
}
