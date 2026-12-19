/**
 * row — one workspace in the rail: its status mark, name, badges, when-column,
 * detail panel, family, and the verb menu.
 *
 * THE MESSAGE TREE IS THE UI TREE. Every drawn box below is one message of
 * `frontend.v1.RosterRow` and every message is one box, so nothing here is
 * derived: the highlight comes from `RosterRowCurrent.current` (never from
 * comparing against `WorkspaceRoster.current`), the receded styling from
 * `RosterRowFinished.finished`, the display mode from `RosterRowViewed` (see
 * `viewed.ts`, which decides it from the wire alone), the badge from the
 * resolver-composed label, and
 * the when-column from whichever arm the daemon chose — this end applies no
 * precedence of its own.
 *
 * THE ROW CLICK IS SelectInEditor AND NOTHING ELSE (R8). Cross-workspace
 * navigation is the host's to perform; the rail only says which workspace the
 * user picked, the daemon relays it to the editor, which switches as it does
 * for a key, and the roster's new `current` arrives on the stream.
 *
 * WHAT TICKS AND WHAT DOES NOT. The when-column's arms that ship an INSTANT
 * (`merged`, `backlogged`, and the starts of `sync_merging` and `turn_running`)
 * are animated here off the shared ticker — never a `setInterval` of this
 * module's own. A sync merge and a running turn read exactly what the footer
 * strip's turn clock reads (`liveElapsedReading`, from the start instant the
 * daemon chose), and `no_turn_running` reads "0s" and never ticks (owner
 * request, 2026-10-13).
 */
import { addRowMemory, showRowMemory } from "./memory.js";
import { createControl } from "../control.js";
import { renameOnDoubleClick } from "./rename.js";
import { COVERED_ROW_CLASS, DRAWN_IF_COVERED_ATTRIBUTE, SURFACED_ROW_CLASS } from "./fold-cover-names.js";
import { spaceFold, type SpaceFold } from "./fold.js";
import { paintFoldHides } from "./fold-hides.js";
import { pathedFamilies, type RowFamily, type RowKin } from "./family.js";
import type {
  RosterRow,
  RosterRowClick,
  RosterRowAttention,
  RosterRowFinished,
  RosterRowCurrent,
  RosterRowIdleAsyncUnread,
  RosterRowDetail,
  RosterRowDetailBranch,
  RosterRowDetailChild,
  RosterRowDetailChildReceded,
  RosterRowDetailCommits,
  RosterRowDetailParentBranch,
  RosterRowDetailSummary,
  RosterRowName,
  RosterRowOneShot,
  RosterRowContextHeat,
  RosterRowOpenOwnedPullRequest,
  RosterRowOpening,
  RosterRowMergePaused,
  RosterRowMergeTurn,
  RosterRowWhen,
  RosterRowWhenBacklogged,
  RosterRowWhenMerged,
  RosterRowWhenNoTurnRunning,
  RosterRowWhenSyncMerging,
  RosterRowWhenTurnRunning,
  RosterRowReviving,
  RosterRowViewed,
  RosterRowWorkspace,
  RosterOpenRowRepositoryBlock,
  RosterOpenRowRepositoryDivider,
  RosterOpenRowChildrenFold,
  RosterFoldHides,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import {
  SelectInEditorResponseSchema,
  type SelectInEditorResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_select_in_editor_pb";
import { SetWorkspaceBackloggedResponseSchema, type SetWorkspaceBackloggedError } from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_workspace_backlogged_pb";
import type { FeedId } from "../../../proto/gen/ts/frontend/v1/feed_pb";
import type { WorkspaceRef } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { formatTickedAge } from "../duration.js";
import { contextFigureColor } from "../topbar/context-chip.js";
import { sameLocalDate } from "../clock.js";
import { liveElapsedReading, settledElapsedClock } from "../elapsed-clock.js";
import { createLogger, type LogMessage } from "../log.js";
import { msOf, requireCase, requireMessage, unreachableArm } from "../rpc/strict.js";
import { MalformedView } from "../rpc/malformed.js";
import { tickPaint } from "./tick-paint.js";
import type { SidebarContext } from "./context.js";
import { toggleHiddenDropdown } from "./dropdowns.js";
import { markReviving } from "./reviving.js";
import { viewedMode } from "./viewed.js";
import { nameArmOf, rosterRowMark, type RosterStatusCase, type RowMarkers } from "./tones.js";
import { drawStatusMark } from "../status-mark.js";
import { drawRecencyGutterSlot } from "./recency-gutters.js";
import { drawTabNumberSlot, fillNumberSlot, TAB_NUMBER_CLASS } from "./tab-numbers.js";
import { applyNameTint, nameTint, tintToneClass, type NameFacts } from "./name-tint.js";
import { markColdGatedName } from "./cold-gate-name.js";
import { drawNameInk } from "./name-ink.js";
import { drawNamePrefix } from "../name-prefix.js";
import { guardMalformed } from "../rpc/guard.js";
import type { Rect } from "../topbar/clamp.js";
import { placeBeside, viewportOf } from "../placement.js";
import {
  closeDetails,
  detailsPanel,
  factHome,
  placeDetailsPanel,
  requireFactHome,
  syncDetailsEntry,
  wireDetailsEntry,
} from "./detail-more.js";
import {
  buildSelectInEditorRequest,
  buildSetWorkspaceBackloggedRequest,
  setWorkspaceBackloggedRefusal,
  type CauseOf,
  buildOpenWorkspaceRequest,
  buildRevertMergeRequest,
  drawRowMenu,
  runOpenWorkspace,
  runSelectVerb,
  runVerb,
  type VerbTarget,
} from "./verbs.js";
import { childrenMatching, queryAll } from "../dom.js";

import { drawMergeStages, drawRosterRowQueue, markWaitingMember, queueMemberMarkOf } from "./queue-space.js";
const log = createLogger("webapp.sidebar.row");

/** Draw FAMILY, a row of one list and its family, at PATH (`drawRosterRow`). */
export function drawRosterFamily(family: RowFamily, sc: SidebarContext, path: string): HTMLElement {
  // A SPACE'S HEADER IS NO STANDARD ROW: it is drawn in place of its lead's
  // row by the Open section's drawer (`roster.ts`, `subsections.ts`), and a
  // family that reaches one here holds a space where only a workspace's row
  // may stand.
  if (family.space !== undefined) throw new MalformedView(`${path}.space`, "a space's header is drawn as a standard row");
  const drawn = drawRosterRow(requireMessage(family.row, `${path}.row`), sc, `${path}.row`, family, path, family.childrenFold, family.foldHides);
  const cover = foldCoverOf(family, path);
  if (cover !== "uncovered") drawn.classList.add(COVERED_ROW_CLASS);
  if (cover === "surfaced") drawn.classList.add(SURFACED_ROW_CLASS);
  drawn.toggleAttribute(DRAWN_IF_COVERED_ATTRIBUTE, family.foldCover?.drawnIfCovered === true);
  const id = drawn.getAttribute("data-roster-row");
  if (id === null) throw new Error(`${path}.row: a drawn row names its workspace`);
  sc.foldFade.apply(id, drawn, cover === "surfaced");
  // A BACKLOGGED OR MERGED ROW'S KEY NUMBER (owner ruling B25) is painted as
  // given, in the slot an open row's tab number takes; an open row's slot is
  // painted after every draw instead (`tab-numbers.ts`).
  if (family.keyNumber !== undefined) {
    const slot = drawn.querySelector<HTMLElement>(`:scope > .row > .${TAB_NUMBER_CLASS}`);
    if (slot === null) throw new Error(`invariant: ${path} is drawn without its number slot`);
    fillNumberSlot(slot, family.keyNumber.number);
  }
  return drawn;
}

/** An open row's standing under the folds (frontend.v1.RosterOpenRowFoldCover's arm). */
export type FoldCover = "uncovered" | "hidden" | "surfaced";

/**
 * FAMILY's standing under the folds, at PATH. THE DAEMON DECIDES IT
 * (frontend.v1.RosterOpenRow.fold_cover): the sidebar never re-derives which
 * fold covers a row from the folds it draws. A row that carries no cover has
 * no fold over it; that every open row carries one is held where the open rows
 * are read (`entries.ts`, `openRowWorkspaces`), never by asking here which
 * list the row is in.
 */
export function foldCoverOf(family: RowFamily, path: string): FoldCover {
  if (family.foldCover === undefined) return "uncovered";
  const arm = requireCase(family.foldCover.cover, `${path}.fold_cover.cover`);
  switch (arm.case) {
    case "uncovered":
    case "hidden":
    case "surfaced":
      return arm.case;
    default: {
      const other: { case: string } = arm;
      return unreachableArm(`${path}.fold_cover.cover`, other.case);
    }
  }
}

export { COVERED_ROW_CLASS, DRAWN_IF_COVERED_ATTRIBUTE, SURFACED_ROW_CLASS };

/**
 * The markers ROW (at PATH) carries, the facts `tones.rosterRowMark` draws its
 * mark from. A ONE-SHOT DRAWN INSIDE ITS ONE-SHOTS SPACE draws its ordinary
 * mark: the space's header alone draws the one-shot glyph (owner ruling B22).
 */
function rowMarkersOf(u: RosterRow, path: string): RowMarkers {
  return {
    oneShot: u.oneShot !== undefined && drawRosterRowOneShot(u.oneShot, `${path}.oneShot`) && u.oneShotsMember === undefined,
    mergeTurn: u.mergeTurn !== undefined && drawRosterRowMergeTurn(u.mergeTurn, `${path}.mergeTurn`),
    mergePaused: u.mergePaused !== undefined && drawRosterRowMergePaused(u.mergePaused, `${path}.mergePaused`),
    // A standing in a GitHub merge queue is no member of a merge queue's space.
    queueMember: u.queue === undefined ? undefined : queueMemberMarkOf(u.queue, `${path}.queue`),
  };
}

/** The facts a row's name ink (`name-tint.ts`) is decided from: ONE statement for a row and for a space header drawn as its lead. */
function nameFactsOf(f: {
  status: RosterStatusCase;
  markers: RowMarkers;
  tone: string;
  shown: string;
  viewed: boolean;
  unreadTurnEnd: string | undefined;
}): NameFacts {
  // AN ACTIVE QUEUE MEMBER'S NAME FOLLOWS ITS SESSION, as its dot does.
  const arm = nameArmOf(f.status, f.markers);
  return {
    shown: f.shown,
    arm,
    tone: f.tone,
    mergeTurn: f.markers.mergeTurn && arm === f.status,
    viewed: f.viewed,
    unreadTurnEnd: f.unreadTurnEnd,
  };
}

/**
 * The status tone class (`tone-red`, ...) the name of ROW (at PATH) is inked
 * in, or undefined while its name draws the resting or the viewed ink. A
 * SPACE'S HEADER DRAWS ITS LEAD'S ROW IN THIS INK (owner request, 2026-12-19,
 * `space-header.ts`), so the lead's status reads on a folded container too.
 */
export function rowInkToneOf(u: RosterRow, path: string): string | undefined {
  const status = requireCase(u.status, `${path}.status`);
  const markers = rowMarkersOf(u, path);
  const workspace = drawRosterRowWorkspace(requireMessage(u.workspace, `${path}.workspace`), `${path}.workspace`);
  const mode = viewedMode(workspace.id, status.case, u.viewed !== undefined && drawRosterRowViewed(u.viewed, `${path}.viewed`));
  const shown = requireCase(requireMessage(u.when, `${path}.when`).shown, `${path}.when.shown`);
  const unreadTurnEnd =
    u.idleAsyncUnread === undefined ? undefined : drawRosterRowIdleAsyncUnread(u.idleAsyncUnread, status.case, `${path}.idleAsyncUnread`);
  const tone = rosterRowMark(status.case, markers).toneClass;
  return tintToneClass(nameTint(nameFactsOf({ status: status.case, markers, tone, shown: shown.case, viewed: mode === "partial", unreadTurnEnd })), tone);
}

/**
 * One roster row, with KIN, its family in its list, nested under it.
 *
 * A ROW IS DRAWN FROM WHAT IT CARRIES, NEVER FROM WHERE IT SITS (owner rulings
 * A1 and A2, 2026-12-04, `docs/PLAN-sidebar-spaces-and-leads.md`): the Open,
 * Recently Merged and Backlog lists draw a workspace the one way, and this
 * drawer is never told which list it draws for. Where a list's workspaces
 * have less to show, the daemon leaves the marker off the row, and the slot
 * stays empty; what a click does is the row's own `click`
 * (frontend.v1.RosterRowClick, `rowReturns`).
 *
 * Returns the WHOLE subtree — the row line, the detail panel and the children
 * — because a row IS its family in this view: a child is drawn by this same
 * function, one generation down. FAMILY_PATH is the list row's path, the one
 * the children's paths hang off.
 */
export function drawRosterRow(
  u: RosterRow,
  sc: SidebarContext,
  path: string,
  kin: RowKin = {},
  familyPath: string = path,
  childrenFold?: RosterOpenRowChildrenFold,
  foldHides?: RosterFoldHides,
): HTMLElement {
  const workspace = drawRosterRowWorkspace(
    requireMessage(u.workspace, `${path}.workspace`),
    `${path}.workspace`,
  );
  const name = drawRosterRowName(requireMessage(u.name, `${path}.name`), `${path}.name`);
  const status = requireCase(u.status, `${path}.status`);
  const current = drawRosterRowCurrent(
    requireMessage(u.current, `${path}.current`),
    `${path}.current`,
  );
  const finished = drawRosterRowFinished(
    requireMessage(u.finished, `${path}.finished`),
    `${path}.finished`,
  );
  const returns = rowReturns(u.click, `${path}.click`);
  const opening = u.opening !== undefined && drawRosterRowOpening(u.opening, `${path}.opening`);
  log.debug("drawing a roster row", {
    operation: "sidebar.row",
    context: {
      workspace: workspace.id,
      status: status.case,
      current,
      finished,
      opening,
      children: kin.children?.length ?? 0,
      repositoryBlocks: kin.repositoryBlocks?.length ?? 0,
    },
  });

  // THE ROW CARRIES ITS OWN TONE. The status mark repeats it on the dot, but
  // the semantic color of a workspace belongs to the whole row: the hook
  // contract targets `[data-roster-row]` for `tone-<color>`, so the class is
  // set here, from the same one vocabulary table the mark reads.
  // PRESENCE IS THE FACT: only a one-shot carries the mark, and its glyph
  // replaces the dot while the one-shot works, and a merge in flight running a turn draws the merge glyph in place
  // of the turn's mark (`tones.rosterRowMark`).
  const markers = rowMarkersOf(u, path);

  const mark = rosterRowMark(status.case, markers);
  const ws = document.createElement("div");
  ws.className = `ws ${mark.toneClass}`;
  ws.setAttribute("data-roster-row", workspace.id);
  ws.setAttribute("data-arm", status.case);
  sc.drawnStatus.note(workspace.id, { arm: status.case, source: "daemon" });
  // THE PAGE ON SCREEN LEADS THE ROSTER (sidebar.ts `markShown`): a row the
  // webhost has just shown is highlighted before the daemon's push names it
  // current, and no push from before that moment moves the highlight back.
  const highlighted = drawnHighlight(sc, workspace, current);
  paintCurrent(ws, highlighted);
  if (finished) ws.setAttribute("data-finished", "true");
  // A FINISHED ROW RECEDES (owner request, 2026-10-13).
  if (finished) ws.classList.add("receded");
  // THE HIGHLIGHTED ROW'S NUMBER IS WHITE (selection-fade.ts): a row drawn
  // highlighted moves the highlight to it, and a redraw mid-fade joins the
  // fade where the clock says it has got to.
  sc.selectionFade.apply(workspace.id, ws, highlighted);
  // THE DETAIL IS A DROPDOWN, transient to this page (owner ruling,
  // 2026-10-06), so its openness is the page's own and survives a redraw.
  if (sc.openDetails.has(workspace.id)) ws.classList.add("open");

  // A WORKSPACE BEING OPENED IS SELECTABLE (owner request, 2026-12-14, which
  // supersedes the ruling of 2026-10-12 that it took no click): its row draws
  // the grey `inactive` arm while the `opening` marker stands, and a click
  // selects it like any row. The editor lands on it once the daemon answers
  // it open (roster.el `agent-repl-roster-apply-current`), so an open that
  // takes minutes never leaves its row dead to the click.
  const line = document.createElement("div");
  line.className = "row";
  line.setAttribute("data-select", "");
  // THE SPACE A PARENT ROW LEADS FOLDS ON A CLICK OF THE ROW WHILE IT IS THE
  // SELECTION (owner rulings B8 and B9): the row's own children fold, held by
  // the daemon (`fold.ts`). A row with no children has no fold.
  const fold = childrenFold === undefined ? undefined : spaceFold(ws, sc, workspace, childrenFold, `${familyPath}.childrenFold`);
  line.addEventListener("click", (event) => {
    event.preventDefault();
    if (returns.length > 0) {
      clickReturningRow(returns, ws, line, sc, workspace);
      return;
    }
    selectOrFold({ drawn: ws, box: ws, control: line, sc, workspace, fold, kind: "row", narrow: event.shiftKey });
  });
  line.addEventListener("contextmenu", (event) => {
    event.preventDefault();
    toggleRowMenu(ws, { sc, workspace, name, kind: "workspace" });
  });

  // A ROW LEADS WITH ITS EMACS TAB NUMBER (owner request, 2026-10-17), filled
  // in by the roster drawer once the push is drawn (`tab-numbers.ts`), and
  // left of it the recency walk's gutter (`recency-gutters.ts`). A row with no
  // tab keeps both slots empty, so every list's names align.
  line.appendChild(drawRecencyGutterSlot());
  line.appendChild(drawTabNumberSlot());
  const statusMark = drawStatusMark(status.case, `${path}.status`, markers);
  line.appendChild(statusMark);

  // THE NAME'S PREFIX STANDS BEFORE IT (`name-prefix.ts`): the priority icon,
  // then the emoji-ack glyph, each mark its own element, so nothing drawn on the name below
  // (tint, breath, ink, rename) touches it.
  const prefix = drawNamePrefix(u.name?.prefix, `${path}.name.prefix`);
  if (prefix !== undefined) line.appendChild(prefix);
  const label = document.createElement("span");
  label.className = "name";
  label.textContent = name;
  // A COLD GATE STRIKES THE NAME, in every section (`cold-gate-name.ts`).
  if (status.case === "coldGate") markColdGatedName(label);
  // THE DISPLAY MODE GREYS THE NAME ALONE: the dot keeps its tone. `viewed.ts`
  // decides it, from the wire's marker alone: the daemon resolves it with the
  // status it rides on.
  const mode = viewedMode(
    workspace.id,
    status.case,
    u.viewed !== undefined && drawRosterRowViewed(u.viewed, `${path}.viewed`),
  );
  // The name's ink is `name-tint.ts`'s (below), which keeps a working or
  // merging name in its color.
  if (mode === "partial") ws.setAttribute("data-viewed", "true");
  // THE UNREAD TURN END UNDER A BACKGROUND ROW inks its name (owner ruling,
  // 2026-11-25, `name-tint.ts`), and tags the row.
  let unreadTurnEnd: string | undefined;
  if (u.idleAsyncUnread !== undefined) {
    unreadTurnEnd = drawRosterRowIdleAsyncUnread(u.idleAsyncUnread, status.case, `${path}.idleAsyncUnread`);
    ws.setAttribute("data-unread-turn-end", unreadTurnEnd);
  }
  // THE REVIVING SHIMMER IS THE NAME'S TOO, and only while the wire carries
  // the marker: the daemon lowers it when the revival ends, whichever way.
  if (u.reviving !== undefined && drawRosterRowReviving(u.reviving, `${path}.reviving`)) {
    markReviving(ws, label);
  }
  // THE NAME BREATHES, NOT THE MARK (owner request, 2026-10-14): a row whose
  // mark's motion is a breath fades its name light to dark and back, and the
  // mark stands still.
  if (mark.motion !== "still") label.classList.add(mark.motion);
  // THE NAME'S INK (owner rulings, 2026-11-23 and 2026-11-25, `name-tint.ts`):
  // a working or merging name holds its status color, and an idle name, an
  // async-merging one included, wears its color until the row is viewed.
  const shown = requireCase(requireMessage(u.when, `${path}.when`).shown, `${path}.when.shown`);
  applyNameTint(
    label,
    nameTint(
      nameFactsOf({ status: status.case, markers, tone: mark.toneClass, shown: shown.case, viewed: mode === "partial", unreadTurnEnd }),
    ),
  );
  // THE LOOPS RUN ON THE COMPOSITOR (2026-11-16): the breath and the shimmer
  // move copies of the name (`name-ink.ts`), never its color or its mask.
  drawNameInk(label, name);
  // A DOUBLE CLICK RENAMES only a row whose click selects it in place: the
  // two clicks of a double click each run the row's click, and a click that
  // brings the workspace back moves the row under the rename.
  if (returns.length === 0) renameOnDoubleClick(label, sc, workspace, name);
  // A ROW STANDING IN A MERGE QUEUE SAYS HOW (`queue-space.ts`): a waiting
  // merge's place before its name, an active one's word after it, an evicted
  // one's word and re-enqueue control.
  const standing =
    u.queue === undefined
      ? undefined
      : drawRosterRowQueue(u.queue, status.case, sc, (control) =>
          void guardMalformed(sc.ctx, "sidebar.merge-queue.cold-gate-select", selectWorkspace(control, sc, workspace)),
        `${path}.queue`);
  if (standing?.place !== undefined) line.appendChild(standing.place);
  if (standing?.waiting === true) markWaitingMember(ws, workspace);
  line.appendChild(label);
  // A ROW WHOSE FOLDED CHILDREN HIDE A WORKSPACE SAYS HOW MANY, after its
  // name, and its name is struck (`fold-hides.ts`).
  paintFoldHides(ws, label, foldHides, `${familyPath}.foldHides`);
  if (standing?.word !== undefined) line.appendChild(standing.word);
  if (standing?.requeue !== undefined) line.appendChild(standing.requeue);

  // PRESENCE, NEVER A SENTINEL: an absent marker or badge draws nothing at
  // all rather than an empty element holding its place.
  if (u.attention !== undefined) {
    const marker = drawRosterRowAttention(u.attention, `${path}.attention`);
    ws.setAttribute("data-attention", "");
    line.appendChild(marker);
    // The MARKER blinks, not the row: `data-blink` belongs to the element the
    // cadence paints, which is the one the hook contract points at.
    sc.attention.mark(workspace.id, marker);
  }

  const when = requireMessage(u.when, `${path}.when`);
  const duration = drawRosterRowWhen(when, sc, `${path}.when`);
  // AN OPEN OWNED PULL REQUEST INKS THE DURATION GREEN (owner request,
  // 2026-11-19): the green the `ready` arm paints the rest of the row.
  if (
    u.openOwnedPullRequest !== undefined &&
    drawRosterRowOpenOwnedPullRequest(u.openOwnedPullRequest, `${path}.openOwnedPullRequest`)
  ) {
    duration.setAttribute("data-open-owned-pull-request", "");
  }
  // A LONG CONTEXT INKS THE DURATION BY HOW FULL THE WINDOW IS (owner request,
  // 2026-11-21): the topbar chip's own gradient. The daemon states the marker only from 400,000 tokens, so absent means the
  // ordinary ink. Inline, so it wins over the green an open pull request gives.
  if (u.contextHeat !== undefined) {
    const heat = drawRosterRowContextHeat(u.contextHeat, `${path}.contextHeat`);
    duration.setAttribute("data-context-heat", "");
    duration.style.color = contextFigureColor(heat);
  }
  line.appendChild(duration);
  const target: VerbTarget = { sc, workspace, name, kind: "workspace" };
  const more = drawMenuControl(ws, target);
  line.appendChild(more);
  ws.appendChild(line);
  // THE MENU IS ALWAYS DRAWN, hidden until it is asked for. Building it lazily
  // made the row's verbs exist only after a click, which is a different DOM
  // than the contract describes; the reveal is now visibility alone.
  ws.appendChild(drawRowMenu(target, standing?.discard));
  // A ROW WITH SEVERAL RETURNS OFFERS THEM, drawn with the row and hidden
  // until the row is clicked, like the verb menu.
  if (returns.length > 1) ws.appendChild(drawReturnChoices(returns, line, sc, workspace));

  const detail = drawRosterRowDetail(requireMessage(u.detail, `${path}.detail`), `${path}.detail`);
  // A ROW'S PANEL STATES ITS WORKSPACE'S MEMORY (memory.ts), fetched while
  // the panel is open.
  addRowMemory(sc, ws, detail, workspace);
  ws.appendChild(detail);
  // The hover wiring listens on the panel too, so the pointer can travel from
  // the row into it without it closing.
  installHoverPanel(ws, line, { duration, more }, detail, sc, workspace.id);

  appendRowKids(ws, kin, familyPath, (child, childPath) => drawRosterFamily(child, sc, childPath), (label, main) =>
    void guardMalformed(sc.ctx, "sidebar.repo-divider.select", selectWorkspace(label, sc, main)),
  );
  // THE STATUS MARK IS NO CONTROL (owner request, 2026-11-21, held for every
  // row since the space's click rule took the children fold from it): a
  // click on it neither folds nor reaches the row's select click. The fold
  // hides the whole `.kids` box, so a block's rows fold with the rest.
  swallowMarkClick(statusMark);
  return ws;
}

/**
 * Make MARK, a row's status mark, a no-op: a click on it neither folds nor
 * reaches the row's click.
 */
export function swallowMarkClick(mark: HTMLElement): void {
  mark.addEventListener("click", (event) => {
    event.preventDefault();
    event.stopPropagation();
  });
}

/** The attribute a drawn row or space header wears while it is drawn as the selection. */
export const CURRENT_ATTRIBUTE = "data-current";

/** The class a drawn row or space header wears while it is drawn as the selection. */
export const CURRENT_CLASS = "current";

/**
 * Whether the row of WORKSPACE, whose wire says CURRENT, is drawn as the
 * selection. THE PAGE ON SCREEN LEADS THE ROSTER (sidebar.ts `markShown`): a
 * row the webhost has just shown is highlighted before the daemon's push
 * names it current, and no push from before that moment moves the highlight
 * back.
 */
export function drawnHighlight(sc: SidebarContext, workspace: WorkspaceRef, current: boolean): boolean {
  const ahead = sc.shownAhead();
  return ahead === null ? current : ahead === workspace.id;
}

/** Paint on DRAWN, a row's box or a space's header, whether it is drawn as the selection. */
export function paintCurrent(drawn: HTMLElement, highlighted: boolean): void {
  drawn.classList.toggle(CURRENT_CLASS, highlighted);
  if (highlighted) drawn.setAttribute(CURRENT_ATTRIBUTE, "true");
  else drawn.removeAttribute(CURRENT_ATTRIBUTE);
}

/** What a click on a row or a space's header acts on. */
export interface SelectOrFold {
  /** The element drawn as the selection or not: a row's box, or a space's header. */
  drawn: HTMLElement;
  /** The box the fold folds: a row's box, or a space's box. */
  box: HTMLElement;
  /** The control a refusal is drawn beside, and the fold's control. */
  control: HTMLElement;
  sc: SidebarContext;
  /** The row's workspace: the lead of the space it folds. */
  workspace: WorkspaceRef;
  /** The space's fold; undefined for a row or header with no children. */
  fold: SpaceFold | undefined;
  /** A space's header, or a workspace's own row. */
  kind: "header" | "row";
  /** The click was a shift-click: it narrows the number keys to the workspace's space (B21). */
  narrow: boolean;
}

/**
 * THE ONE CLICK RULE of a row and of a space's header (owner ruling,
 * 2026-12-14): A CLICK ON A CONTAINER THAT IS NOT THE SELECTION ONLY SELECTS
 * IT, and never changes its fold. Only a click on a container already drawn
 * as the selection asks for its other fold. A container is a repository's,
 * a subsection's or another space's header, or a parent workspace's row; a
 * row leading nothing always selects.
 *
 * A SHIFT-CLICK (NARROW) ALWAYS SELECTS, asking the number keys narrowed to
 * the workspace's space (owner ruling B21,
 * `docs/protobuf-design/2026-12-05-narrowed-keys.md`): on the selection too,
 * where it never folds.
 */
export function selectOrFold(u: SelectOrFold): void {
  if (!u.narrow && u.fold !== undefined && u.drawn.hasAttribute(CURRENT_ATTRIBUTE)) {
    log.debug("a click on the selected container asks for its other fold", {
      operation: "sidebar.row.click-fold",
      context: { workspace: u.workspace.id, kind: u.kind },
    });
    u.fold.gesture(u.box, u.control);
    return;
  }
  void guardMalformed(u.sc.ctx, "sidebar.row.select", selectWorkspace(u.control, u.sc, u.workspace, undefined, u.narrow));
}

/**
 * Append KIN, the family of the list row at FAMILY_PATH, to its box WS, each
 * row drawn by DRAW, in the one `.kids` box the search and the stylesheet look
 * for a nested row in: the own-repository children first, then each
 * repository block (`drawRosterOpenRowRepositoryBlock`), each divider's name
 * selecting through SELECT_MAIN. A row with no kin draws no box.
 */
export function appendRowKids(
  ws: HTMLElement,
  kin: RowKin,
  familyPath: string,
  draw: (child: RowFamily, childPath: string) => HTMLElement,
  selectMain: SelectMainWorkspace,
): void {
  const children = kin.children ?? [];
  const blocks = kin.repositoryBlocks ?? [];
  if (children.length === 0 && blocks.length === 0) return;
  const kids = kidsBoxOf(ws);
  for (const child of pathedFamilies(children, `${familyPath}.children`)) kids.appendChild(draw(child.family, child.path));
  blocks.forEach((block, b) =>
    kids.appendChild(drawRosterOpenRowRepositoryBlock(block, `${familyPath}.repositoryBlocks[${b}]`, draw, selectMain)),
  );
}

/** The class of a row's box of nested rows (`appendRowKids`). */
export const KIDS_CLASS = "kids";

/**
 * WS's box of nested rows: the one it holds, or an empty one appended when it
 * holds none. An empty box draws nothing, so a drag can make one to stand its
 * slot in when the row it is dropped onto has no children yet (`subsections.ts`).
 */
export function kidsBoxOf(ws: HTMLElement): HTMLElement {
  const held = childrenMatching<HTMLElement>(ws, `.${KIDS_CLASS}`);
  if (held.length > 1) throw new Error("invariant: a row holds at most one box of nested rows");
  if (held[0] !== undefined) return held[0];
  const kids = document.createElement("div");
  kids.className = KIDS_CLASS;
  ws.appendChild(kids);
  return kids;
}

/**
 * What a click on a divider's repository name does with the main workspace it
 * names: select it, LABEL being the control a refusal is drawn beside.
 */
export type SelectMainWorkspace = (label: HTMLElement, main: WorkspaceRef) => void;

/** The class of a repository block in a family (frontend.v1.RosterOpenRowRepositoryBlock). */
export const REPOSITORY_BLOCK_CLASS = "sb-repo-block";

/** The attribute naming a repository block's repository, the key a block move names. */
export const REPOSITORY_BLOCK_ATTRIBUTE = "data-repository-block";

/** The class of a repository divider, heading its block (frontend.v1.RosterOpenRowRepositoryDivider). */
export const REPOSITORY_DIVIDER_CLASS = "sb-repo-divider";

/**
 * Draw U, one other repository's children of a row: its divider, then its
 * rows, each drawn by DRAW. The rows sit at the same depth as the row's
 * own-repository children, so they indent exactly as those do; the divider
 * adds no indent of its own. The block is the unit a drag of its divider
 * moves (`subsections.ts`).
 */
export function drawRosterOpenRowRepositoryBlock(
  u: RosterOpenRowRepositoryBlock,
  path: string,
  draw: (child: RowFamily, childPath: string) => HTMLElement,
  selectMain: SelectMainWorkspace,
): HTMLElement {
  const repository = requireMessage(u.repository, `${path}.repository`);
  if (repository.id === "") throw new Error(`${path}.repository.id: a repository block names its repository`);
  if (u.rows.length === 0) throw new Error(`${path}.rows: a repository block holds at least one row`);
  const block = document.createElement("div");
  block.className = REPOSITORY_BLOCK_CLASS;
  block.setAttribute(REPOSITORY_BLOCK_ATTRIBUTE, repository.id);
  block.appendChild(drawRosterOpenRowRepositoryDivider(requireMessage(u.divider, `${path}.divider`), `${path}.divider`, selectMain));
  for (const row of pathedFamilies(u.rows, `${path}.rows`)) block.appendChild(draw(row.family, row.path));
  return block;
}

/** The attribute a divider's name wears when a click on it selects the repository's main workspace. */
export const DIVIDER_MAIN_WORKSPACE_ATTRIBUTE = "data-main-workspace";

/**
 * Draw U, the divider heading a repository block: a rule, the repository's
 * name, a rule, as the deploy queue heads a repository's group, starting at
 * the block's rows' indent and ending where the rows' durations begin.
 *
 * THE NAME SELECTS THE REPOSITORY'S MAIN WORKSPACE (owner request,
 * 2026-11-09) when the daemon names one (`main_workspace`): a click sends the
 * same SelectInEditor a row click sends, through SELECT_MAIN. With none named,
 * the name is plain text.
 */
export function drawRosterOpenRowRepositoryDivider(
  u: RosterOpenRowRepositoryDivider,
  path: string,
  selectMain: SelectMainWorkspace,
): HTMLElement {
  if (u.name === "") throw new Error(`${path}.name: a repository divider names its repository`);
  const divider = document.createElement("div");
  divider.className = REPOSITORY_DIVIDER_CLASS;
  const label = document.createElement("span");
  label.className = "sb-label";
  label.textContent = u.name;
  const main = u.mainWorkspace;
  if (main !== undefined) {
    if (main.id === "") throw new Error(`${path}.main_workspace.id: a divider's main workspace names a workspace`);
    label.setAttribute(DIVIDER_MAIN_WORKSPACE_ATTRIBUTE, main.id);
    label.setAttribute("data-select", "");
    label.addEventListener("click", (event) => {
      event.preventDefault();
      event.stopPropagation();
      selectMain(label, main);
    });
  }
  divider.appendChild(label);
  return divider;
}

/** The workspace the row IS — the echo token every gesture travels back with. */
export function drawRosterRowWorkspace(u: RosterRowWorkspace, path: string): WorkspaceRef {
  return requireMessage(u.workspace, `${path}.workspace`);
}

/** The row's display name. Never an identity; never a join key. */
export function drawRosterRowName(u: RosterRowName, path: string): string {
  void path;
  return u.text;
}

/** The selected-workspace highlight, as the RESOLVER states it. */
export function drawRosterRowCurrent(u: RosterRowCurrent, path: string): boolean {
  void path;
  return u.current;
}

/**
 * The VIEWED marker: the row's display mode, PARTIAL when it is present.
 *
 * The message is EMPTY — presence is the fact — so this answers `true` for a
 * marker that is there at all. Whether the row actually DRAWS partial is not
 * decided here: `viewed.ts` owns that decision.
 */
export function drawRosterRowViewed(u: RosterRowViewed, path: string): boolean {
  void u;
  void path;
  return true;
}

/**
 * The UNREAD-TURN-END marker of an `idle_async` row: which turn end's result
 * stands unread under the background, as the status arm it draws once the
 * background ends. The row's name is inked with that arm's tone.
 *
 * A marker on any arm but `idleAsync`, or one whose oneof sets no arm, is a
 * contract breach and throws rather than guessing a color.
 */
export function drawRosterRowIdleAsyncUnread(u: RosterRowIdleAsyncUnread, arm: string, path: string): RosterStatusCase {
  if (arm !== "idleAsync") {
    throw new MalformedView(path, `the marker stands on arm '${arm}', and only an idleAsync row may carry it`);
  }
  const end = requireCase(u.turnEnd, `${path}.turnEnd`);
  switch (end.case) {
    case "done":
    case "interrupted":
    case "turnFailed":
      return end.case;
    default: {
      const other: { case: string } = end;
      return unreachableArm(`${path}.turnEnd`, other.case);
    }
  }
}

/**
 * The REVIVING marker: the daemon is bringing this parked workspace's session
 * back up. EMPTY — presence is the fact — so this answers `true` for a marker
 * that is there at all; `reviving.ts` draws the shimmer.
 */
export function drawRosterRowReviving(u: RosterRowReviving, path: string): boolean {
  void u;
  void path;
  return true;
}

/**
 * The ONE-SHOT mark: the workspace was created as a one-shot. EMPTY —
 * presence is the fact — so this answers `true` for a mark that is there at
 * all; `tones.rosterRowMark` decides on which arms its glyph is drawn.
 */
export function drawRosterRowOneShot(u: RosterRowOneShot, path: string): boolean {
  void u;
  void path;
  return true;
}

/**
 * The OPEN-OWNED-PULL-REQUEST marker: the workspace owns a pull request still
 * open. EMPTY -- presence is the fact -- so this answers `true` for a marker
 * that is there at all; the open section inks the row's duration for it.
 */
export function drawRosterRowOpenOwnedPullRequest(u: RosterRowOpenOwnedPullRequest, path: string): boolean {
  void u;
  void path;
  return true;
}

/**
 * The CONTEXT-HEAT marker: the workspace's context holds 400,000 tokens or
 * more. Answers the window fill (0..1) the duration is colored by, which the
 * topbar's `contextFigureColor` refuses outside [0, 1].
 */
export function drawRosterRowContextHeat(u: RosterRowContextHeat, path: string): number {
  void path;
  return u.windowFill;
}

/**
 * The MERGE-TURN marker: the workspace's own merge is in flight and its
 * session runs a turn, which the row's arm draws. EMPTY -- presence is the
 * fact -- so this answers `true` for a marker that is there at all; what it
 * changes is `tones.rosterRowMark`'s.
 */
export function drawRosterRowMergeTurn(u: RosterRowMergeTurn, path: string): boolean {
  void u;
  void path;
  return true;
}

/**
 * The MERGE-PAUSED marker: the merge queue holding the row's merge is paused.
 * EMPTY -- presence is the fact -- so this answers `true` for a marker that is
 * there at all; what it changes is `tones.rosterRowMark`'s.
 */
export function drawRosterRowMergePaused(u: RosterRowMergePaused, path: string): boolean {
  void u;
  void path;
  return true;
}

/**
 * The OPENING marker: the editor is opening this workspace. EMPTY — presence
 * is the fact — so this answers `true` for a marker that is there at all. The
 * row still selects on a click while it stands.
 */
export function drawRosterRowOpening(u: RosterRowOpening, path: string): boolean {
  void u;
  void path;
  return true;
}

/** The receded styling: the workspace exists, its panes are dismissed. */
export function drawRosterRowFinished(u: RosterRowFinished, path: string): boolean {
  void path;
  return u.finished;
}

/**
 * The attention marker.
 *
 * The message is EMPTY — presence is the fact — so the element carries no text
 * of its own; the blink registry drives it, on the one cadence the message
 * specifies.
 */
export function drawRosterRowAttention(u: RosterRowAttention, path: string): HTMLElement {
  void u;
  log.debug("drawing an attention marker", {
    operation: "sidebar.row.attention",
    context: { path },
  });
  const marker = document.createElement("span");
  marker.className = "sb-attn";
  marker.setAttribute("data-attention", "");
  return marker;
}

/**
 * The when-column. ONE value, chosen by the daemon; never unset.
 *
 * A sync merge ticks its elapsed time from when it joined its queue, and a
 * running turn from the start instant the daemon read off the footer's turn
 * clock, both with that clock's own reading, so the row and the strip read
 * the same number; with neither the column counts from the durable instant the
 * last turn ended, or reads the zero reading, "0s", when none has.
 */
export function drawRosterRowWhen(
  u: RosterRowWhen,
  sc: SidebarContext,
  path: string,
): HTMLElement {
  const shown = requireCase(u.shown, `${path}.shown`);
  if (shown.case === "noTurnRunning") {
    const endedMs = drawRosterRowWhenNoTurnRunning(shown.value, `${path}.no_turn_running`);
    if (endedMs === undefined) {
      const idle = settledElapsedClock("when", 0);
      idle.setAttribute("data-when", shown.case);
      return idle;
    }
    const since = document.createElement("span");
    since.className = "when";
    since.setAttribute("data-when", shown.case);
    tickElapsed(since, sc, endedMs);
    return since;
  }
  const when = document.createElement("span");
  when.className = "when";
  when.setAttribute("data-when", shown.case);
  switch (shown.case) {
    case "syncMerging":
      tickElapsed(when, sc, drawRosterRowWhenSyncMerging(shown.value, `${path}.sync_merging`));
      return when;
    case "turnRunning":
      tickElapsed(when, sc, drawRosterRowWhenTurnRunning(shown.value, `${path}.turn_running`));
      return when;
    case "merged":
      tickAge(when, sc, drawRosterRowWhenMerged(shown.value, `${path}.merged`));
      return when;
    case "backlogged":
      // ONLY A DAEMON OF THE PREVIOUS BUILD SENDS THIS ARM, through a
      // handover: a backlogged row is the standard row (A17) and the daemon
      // now sends it the turn clock. Its hide's age is drawn as the bare
      // duration every arm draws; its cache's lapse is drawn nowhere.
      tickAge(when, sc, drawRosterRowWhenBacklogged(shown.value, `${path}.backlogged`));
      return when;
    default: {
      const other: { case: string } = shown;
      return unreachableArm(`${path}.shown`, other.case);
    }
  }
}

/** When the sync merge joined its repository's queue, as an epoch instant. */
export function drawRosterRowWhenSyncMerging(u: RosterRowWhenSyncMerging, path: string): number {
  return msOf(u.startedAtMs, `${path}.started_at_ms`);
}

/** When the running turn started, as an epoch instant: the footer clock's own start. */
export function drawRosterRowWhenTurnRunning(u: RosterRowWhenTurnRunning, path: string): number {
  return msOf(u.startedAtMs, `${path}.started_at_ms`);
}

/**
 * No turn is running: when the last turn ended, as an epoch instant, or
 * undefined when none has ended (the column then reads "0s").
 */
export function drawRosterRowWhenNoTurnRunning(
  u: RosterRowWhenNoTurnRunning,
  path: string,
): number | undefined {
  return u.lastTurnEndedAtMs === undefined
    ? undefined
    : msOf(u.lastTurnEndedAtMs, `${path}.last_turn_ended_at_ms`);
}

/** When the workspace's merge settled, as an epoch instant. */
export function drawRosterRowWhenMerged(u: RosterRowWhenMerged, path: string): number {
  return msOf(u.atMs, `${path}.at_ms`);
}

/** When the workspace was backlogged, as an epoch instant. */
export function drawRosterRowWhenBacklogged(u: RosterRowWhenBacklogged, path: string): number {
  return msOf(u.atMs, `${path}.at_ms`);
}

/**
 * The detail panel: its lines, each PRESENT OR ABSENT by message presence.
 *
 * An absent line is OMITTED, never drawn blank — which is why each field is
 * checked for presence rather than for a non-empty string. The panel itself is
 * always built; whether it is shown is the row's local expansion.
 */
export function drawRosterRowDetail(u: RosterRowDetail, path: string): HTMLElement {
  const detail = document.createElement("div");
  detail.className = "detail";
  const lines: Array<[string, string]> = [];
  if (u.branch !== undefined) {
    lines.push(["branch", drawRosterRowDetailBranch(u.branch, `${path}.branch`)]);
  }
  if (u.parentBranch !== undefined) {
    lines.push(["from", drawRosterRowDetailParentBranch(u.parentBranch, `${path}.parent_branch`)]);
  }
  if (u.commits !== undefined) {
    lines.push(["commits", String(drawRosterRowDetailCommits(u.commits, `${path}.commits`))]);
  }
  // EACH LINE IS STATED IN ITS HOME (detail-more.ts `FACT_HOMES`): the panel,
  // or the details popup behind the entry at its bottom.
  const list = document.createElement("dl");
  const details = document.createElement("dl");
  for (const [label, value] of lines) appendDetailLine(factHome(label) === "panel" ? list : details, label, value);
  if (list.childElementCount > 0) detail.appendChild(list);
  if (u.summary !== undefined) {
    requireFactHome("summary", "panel");
    const summary = document.createElement("p");
    summary.className = "summary";
    summary.textContent = drawRosterRowDetailSummary(u.summary, `${path}.summary`);
    detail.appendChild(summary);
  }
  // A MERGE AT ITS QUEUE'S HEAD DRAWS ITS STAGES (`queue-space.ts`): the
  // strip the queue's card drew before the queue was a space.
  if (u.mergeStages.length > 0) {
    requireFactHome("stages", "panel");
    detail.appendChild(drawMergeStages(u.mergeStages, `${path}.merge_stages`));
  }
  // THE CHILDREN BLOCK IS DRAWN IF AND ONLY IF THERE ARE CHILDREN (owner
  // request, 2026-10-20): every workspace whose recorded parent is this one,
  // wherever the rail draws it, so a child that is finished, merged or backlogged
  // is still named here.
  if (u.children.length > 0) {
    requireFactHome("children", "panel");
    const block = document.createElement("div");
    block.className = "children";
    const head = document.createElement("div");
    head.className = "children-head";
    head.textContent = "children";
    block.appendChild(head);
    const items = document.createElement("ul");
    u.children.forEach((child, i) => items.appendChild(drawRosterRowDetailChild(child, `${path}.children[${i}]`)));
    block.appendChild(items);
    detail.appendChild(block);
  }
  if (details.childElementCount > 0) {
    detailsPanel(detail).appendChild(details);
    syncDetailsEntry(detail);
  }
  log.debug("drawing a row's detail panel", {
    operation: "sidebar.row.detail",
    context: {
      path,
      branch: u.branch !== undefined,
      parent_branch: u.parentBranch !== undefined,
      commits: u.commits !== undefined,
      summary: u.summary !== undefined,
      children: u.children.length,
      details: details.childElementCount / 2,
    },
  });
  return detail;
}

/**
 * One child in the detail panel's children block: its name, receded exactly
 * when its own row recedes.
 */
export function drawRosterRowDetailChild(u: RosterRowDetailChild, path: string): HTMLElement {
  const workspace = requireMessage(u.workspace, `${path}.workspace`);
  const item = document.createElement("li");
  item.className = "child";
  item.setAttribute("data-child", workspace.id);
  item.textContent = u.name;
  if (u.receded !== undefined && drawRosterRowDetailChildReceded(u.receded, `${path}.receded`)) {
    item.classList.add("receded");
  }
  return item;
}

/** The receded marker of a detail panel child. EMPTY: presence is the fact. */
export function drawRosterRowDetailChildReceded(u: RosterRowDetailChildReceded, path: string): boolean {
  void u;
  void path;
  return true;
}

/** The workspace's own git branch. Display only. */
export function drawRosterRowDetailBranch(u: RosterRowDetailBranch, path: string): string {
  void path;
  return u.name;
}

/** The branch this workspace was cut from and merges back into. */
export function drawRosterRowDetailParentBranch(
  u: RosterRowDetailParentBranch,
  path: string,
): string {
  void path;
  return u.name;
}

/**
 * How many commits the workspace's branch holds beyond its merge-base with
 * the branch it was cut from; on a merged row, the commits its merge landed.
 */
export function drawRosterRowDetailCommits(u: RosterRowDetailCommits, path: string): number {
  void path;
  return u.count;
}

/** The workspace's last prompt summary, in its own voice. */
export function drawRosterRowDetailSummary(u: RosterRowDetailSummary, path: string): string {
  void path;
  return u.text;
}

/**
 * Wire a drawn row's line and panel to the page's hover gesture
 * (`row-hover.ts`), which owns the timers and the openness so a redraw can
 * neither drop a gesture in flight nor leave a thrown-away row acting.
 *
 * Openness is the row's `.open` class, remembered by THIS page
 * (`SidebarContext.openDetails`), so a redraw arriving while the pointer rests
 * on a row keeps that row's panel open. It is a dropdown, transient to the
 * page that opened it, never the daemon's view state (owner ruling,
 * 2026-10-06).
 *
 * THE POINTER'S TRIGGER IS THE ROW'S WHOLE LINE, in every section alike: the
 * open workspaces section, the Backlog and Recently Merged (owner requests,
 * 2026-10-31, which retired the duration field as the only trigger of
 * 2026-10-14). The panel opens once the pointer has rested anywhere on the
 * line for `HOVER_OPEN_DELAY_MS`, at once when it reaches the duration
 * field or the "⋯" control, and the pointer leaving the line for anywhere but the panel closes
 * it.
 *
 * The keyboard gets the same panel through `focusin`/`focusout`.
 */
function installHoverPanel(
  ws: HTMLElement,
  line: HTMLElement,
  instant: { duration: HTMLElement; more: HTMLElement },
  detail: HTMLElement,
  sc: SidebarContext,
  workspaceId: string,
): void {
  const hover = sc.rowHover;
  hover.drawn(workspaceId, { ws, line, detail });
  line.addEventListener("mouseenter", () => {
    hover.enter(workspaceId, "line");
  });
  line.addEventListener("mouseleave", () => {
    hover.leave(workspaceId, "line");
  });
  for (const part of ["duration", "more"] as const) {
    instant[part].addEventListener("mouseenter", () => {
      hover.enter(workspaceId, part);
    });
    instant[part].addEventListener("mouseleave", () => {
      hover.leave(workspaceId, part);
    });
  }
  detail.addEventListener("mouseenter", () => {
    hover.enter(workspaceId, "panel");
  });
  detail.addEventListener("mouseleave", () => {
    hover.leave(workspaceId, "panel");
  });
  wireDetailsEntry(detail, () => {
    placeDetailsPanel(detail, measureBox, viewportOf());
  });
  line.addEventListener("focusin", () => {
    hover.focusIn(workspaceId);
  });
  line.addEventListener("focusout", (event) => {
    hover.focusOut(workspaceId, event.relatedTarget);
  });
}

/**
 * Show or hide a row's detail panel. The panel is fixed-positioned, so it is
 * placed the moment it is shown, measured where it now stands rather than
 * where the last draw left it.
 */
export function paintRowDetail(ws: HTMLElement, open: boolean): void {
  ws.classList.toggle("open", open);
  showRowMemory(ws, open);
  if (open) placeRowDetail(ws);
  else {
    const detail = ws.querySelector<HTMLElement>(":scope > .detail");
    if (detail !== null) closeDetails(detail);
  }
}

/** An element's laid-out box. */
const measureBox = (el: Element): Rect => el.getBoundingClientRect();


/**
 * Where an OPEN row's detail panel lands.
 *
 * THE PANEL LEAVES THE RAIL (owner ruling 3, 2026-09-13). It may extend past
 * the sidebar's width into the feed to gain room, and it must never be cut off
 * by the window. `#ws-sidebar` clips its content (`overflow: hidden`) and its
 * scroller clips it again, so an in-flow panel could only ever be as wide as
 * the rail and was cropped at the rail's bottom edge; `position: fixed` is the
 * one positioning that escapes BOTH, since neither ancestor is transformed.
 *
 * THE PANEL GROWS OUT OF THE ROW'S RIGHT EDGE (owner request, 2026-10-14):
 * its top-left corner sits at the top-right corner of the row's own line, so
 * it covers no workspace name or duration in the rail and spills into the
 * feed instead, on the line of the workspace it describes. It may cover the
 * topbar or the footer when the window demands it.
 *
 * Placing it is then arithmetic over rectangles, shared with the topbar
 * reveals — `clampBeside`, which slides it left or up only as far as the
 * window's edges demand and caps its height so it scrolls inside itself
 * instead of running off the bottom. A second implementation of "stay inside
 * the window" is exactly the drift the shared helpers exist to prevent.
 */
export function placeRowDetail(ws: HTMLElement): void {
  const line = ws.querySelector<HTMLElement>(":scope > .row");
  const detail = ws.querySelector<HTMLElement>(":scope > .detail");
  if (line === null || detail === null) return;
  const placement = placeBeside(detail, line.getBoundingClientRect(), viewportOf());
  log.debug("placing a row's detail panel", {
    operation: "sidebar.row.detail-place",
    verbosity: "verbose",
    context: {
      workspace: ws.getAttribute("data-roster-row"),
      left: placement.left,
      top: placement.top,
      max_height: placement.maxHeight,
    },
  });
  // Its details popup, when open, stands beside it wherever it now stands.
  placeDetailsPanel(detail, measureBox, viewportOf());
}

/**
 * Re-place every open row's panel under ROOT.
 *
 * The rail calls it once after each draw — a detached tree measures as zeros,
 * so a row drawn already-expanded can only be placed once it is on the page —
 * and again whenever the window resizes or anything scrolls, because a fixed
 * panel does not travel with the row that anchors it.
 */
export function placeOpenRowDetails(root: ParentNode): void {
  for (const ws of queryAll<HTMLElement>(root, ".ws.open")) placeRowDetail(ws);
}

/** The "…" control that opens a row's verb menu, and the right-click's twin. */
export function drawMenuControl(ws: HTMLElement, target: VerbTarget): HTMLElement {
  const more = createControl();
  more.className = "sb-more";
  more.textContent = "⋯";
  more.title = `${target.kind} actions`;
  more.addEventListener("click", (event) => {
    event.preventDefault();
    event.stopPropagation();
    toggleRowMenu(ws, target);
  });
  return more;
}

/**
 * Open (or close) the row's verb menu: a popup beside the row's line, where
 * its hover panel stands, held by the page's one menu owner (`row-menu.ts`).
 * The row's pending hover open is cancelled, so the panel the pointer resting
 * on the line would open does not take the menu's place.
 */
export function toggleRowMenu(ws: HTMLElement, target: VerbTarget): void {
  target.sc.rowHover.cancelOpening(target.workspace.id);
  target.sc.rowMenus.toggle(target.workspace.id, ws);
}

/**
 * The rail's select: SelectInEditor, echoed, idempotent, and nothing else. A
 * row's click and a merge queue entry's both run it, the entry's naming the
 * merge's bubble to REVEAL when it has one.
 *
 * THE EDITOR MAKES THE SWITCH, as it makes a key's (owner request,
 * 2026-10-23): the daemon relays the click to Emacs, which moves its frame on
 * the request. A page that asked the daemon to select left the frame to
 * follow the roster push the select provoked, which waited on the daemon
 * re-reading its whole registry, some 350ms where a key took 10. A workspace
 * Emacs holds no tab for is selected by the daemon instead; either way the
 * answer says which party made the switch, recorded here at DEBUG.
 */
export async function selectWorkspace(
  line: HTMLElement,
  sc: SidebarContext,
  workspace: WorkspaceRef,
  reveal?: FeedId,
  narrowKeys = false,
): Promise<void> {
  log.info("selecting a workspace from the rail", {
    operation: "sidebar.row.select",
    context: { workspace: workspace.id, reveal: reveal?.value ?? "none", narrow_keys: narrowKeys },
  });
  // The row LINE is the control: a refusal lands as its next sibling, inside
  // the row's own box, exactly where a menu item's refusal lands.
  await runSelectVerb(line, {
    sc,
    rpc: "SelectInEditor",
    call: (client) => client.selectInEditor(buildSelectInEditorRequest(workspace, reveal, undefined, narrowKeys)),
    schema: SelectInEditorResponseSchema,
    took: (response) => noteSelectRoute(response, workspace),
  });
}

/**
 * Record which party made a row click's switch: the editor the click was
 * relayed to, or the daemon, for a workspace the editor holds no tab for. A
 * success naming neither is a malformed view.
 */
export function noteSelectRoute(response: SelectInEditorResponse, workspace: WorkspaceRef): void {
  const result = requireCase(response.result, "SelectInEditorResponse.result");
  if (result.case !== "success") return;
  const route = requireCase(result.value.route, "SelectInEditorResponse.result.success.route");
  switch (route.case) {
    case "relayed":
    case "selected":
      log.debug("the rail's click was {route_text}", {
        operation: "sidebar.row.select-route",
        context: { workspace: workspace.id, route: route.case },
      }, { route_text: route.case === "relayed" ? "relayed to the editor" : "selected by the daemon" });
      return;
    default: {
      const other: { case: string } = route;
      unreachableArm("SelectInEditorResponse.result.success.route", other.case);
    }
  }
}

/**
 * How a row's click brings its workspace back before selecting it, as the
 * row's own click states (frontend.v1.RosterRowClick). Every return is the
 * same two steps (`returnToOpen`) and only the first differs. A row with ONE
 * return runs it on the click; a row with several offers them as a choice
 * list under the row (`drawReturnChoices`), and the user's pick runs.
 *
 *   - `show`: SHOW a backlogged workspace again (owner request, 2026-10-13);
 *     the push that follows moves it back into its groupings and onto the tab
 *     bar.
 *   - `reopen`: REOPEN a finished workspace, and when its merge landed
 *     (`RosterRowClickReopen.revert`) the choice to REOPEN IT AND REVERT ITS
 *     MERGE (owner requests, 2026-10-14 and 2026-10-15). Either way the daemon
 *     restores its worktree and brings its session back, and the push moves
 *     it into the Open section; the revert also queues the brief that has its
 *     agent revert the merge, which the user then follows from the workspace.
 */
export interface RowReturn {
  /** The return's label in the choice list. */
  label: string;
  /** The click's log operation. */
  operation: string;
  /** The click's info record. */
  message: LogMessage;
  /** The verb that brings the workspace back; answers whether it did. */
  bringBack: (line: HTMLElement, sc: SidebarContext, workspace: WorkspaceRef) => Promise<boolean>;
  /**
   * Whether bringing it back opens every repository group folded by hand,
   * the group it was drawn in included (owner request, 2026-10-27;
   * deploys-fold.ts).
   */
  resetsDeploysFolds: boolean;
}

/** The `show` click's return: show a backlogged workspace again. */
export const SHOW_RETURN: RowReturn = {
  label: "Show",
  operation: "sidebar.row.show",
  message: log.message("showing a backlogged workspace from the rail"),
  resetsDeploysFolds: false,
  bringBack: (line, sc, workspace) =>
    runVerb(line, {
      sc,
      rpc: "SetWorkspaceBacklogged",
      call: (client) => client.setWorkspaceBacklogged(buildSetWorkspaceBackloggedRequest(workspace, false)),
      schema: SetWorkspaceBackloggedResponseSchema,
      refusalText: (cause) => setWorkspaceBackloggedRefusal(cause as CauseOf<SetWorkspaceBackloggedError>),
    }),
};

/** The `reopen` click's return: reopen a finished workspace. */
export const REOPEN_RETURN: RowReturn = {
  label: "Reopen",
  operation: "sidebar.row.reopen",
  message: log.message("reopening a finished workspace from the rail"),
  resetsDeploysFolds: true,
  bringBack: (line, sc, workspace) => runOpenWorkspace(line, sc, buildOpenWorkspaceRequest(workspace)),
};

/** The `reopen` click's second return, offered when its merge landed: reopen it and revert the merge. */
export const REVERT_RETURN: RowReturn = {
  label: "Reopen and revert the merge",
  operation: "sidebar.row.revert-merge",
  message: log.message("reopening a merged workspace to revert its merge from the rail"),
  resetsDeploysFolds: true,
  bringBack: (line, sc, workspace) => runOpenWorkspace(line, sc, buildRevertMergeRequest(workspace)),
};

/**
 * The returns a row's CLICK (at PATH) offers, in the order its choice list
 * draws them: none for a click that selects the workspace where it stands. A
 * missing click or arm is malformed.
 */
export function rowReturns(click: RosterRowClick | undefined, path: string): readonly RowReturn[] {
  const arm = requireCase(requireMessage(click, path).click, `${path}.click`);
  switch (arm.case) {
    case "select":
      return [];
    case "show":
      return [SHOW_RETURN];
    case "reopen":
      return arm.value.revert === undefined ? [REOPEN_RETURN] : [REOPEN_RETURN, REVERT_RETURN];
    default: {
      const other: { case: string } = arm;
      return unreachableArm(`${path}.click`, other.case);
    }
  }
}

/**
 * The click of a row that brings its workspace back: its one return runs at
 * once, and several are offered (the row's `.sb-return-choices` list is
 * revealed or hidden).
 */
function clickReturningRow(
  returns: readonly RowReturn[],
  ws: HTMLElement,
  line: HTMLElement,
  sc: SidebarContext,
  workspace: WorkspaceRef,
): void {
  const [only] = returns;
  if (returns.length === 1 && only !== undefined) {
    void guardMalformed(sc.ctx, only.operation, returnToOpen(only, line, sc, workspace));
    return;
  }
  const choices = ws.querySelector<HTMLElement>(":scope > .sb-return-choices");
  if (choices === null) throw new Error(`row ${workspace.id} offers ${returns.length} returns and drew no choice list`);
  toggleHiddenDropdown(sc.dropdowns, "return-choices", choices, [line]);
}

/**
 * The choice list a row with several returns offers: one entry per return,
 * each running it. It opens DOWNWARD inside the row's own box, as the verb
 * menu does, and a pick closes it before the return runs; a refusal lands on
 * the row line, where every return's refusal lands.
 */
export function drawReturnChoices(
  returns: readonly RowReturn[],
  line: HTMLElement,
  sc: SidebarContext,
  workspace: WorkspaceRef,
): HTMLElement {
  const choices = document.createElement("div");
  choices.className = "sb-return-choices list-rows";
  choices.hidden = true;
  for (const back of returns) {
    const entry = createControl();
    entry.className = "sb-menu-item";
    entry.setAttribute("data-row-return", back.operation);
    entry.textContent = back.label;
    entry.addEventListener("click", (event) => {
      event.preventDefault();
      event.stopPropagation();
      choices.hidden = true;
      sc.dropdowns.released(choices);
      void guardMalformed(sc.ctx, back.operation, returnToOpen(back, line, sc, workspace));
    });
    choices.appendChild(entry);
  }
  return choices;
}

/**
 * A return run: bring the workspace back (`RowReturn.bringBack`), then
 * select it, so the user lands on what they clicked. A refused first step
 * selects nothing: the refusal stands on the row instead.
 */
export async function returnToOpen(
  back: RowReturn,
  line: HTMLElement,
  sc: SidebarContext,
  workspace: WorkspaceRef,
): Promise<void> {
  log.log("info", back.message, {
    operation: back.operation,
    context: { workspace: workspace.id },
  });
  const brought = await back.bringBack(line, sc, workspace);
  if (!brought) return;
  if (back.resetsDeploysFolds) sc.deploysFold.reset("a workspace was reopened from the rail");
  await selectWorkspace(line, sc, workspace);
}

/** One `<dt>/<dd>` pair in the detail panel. */
function appendDetailLine(list: HTMLElement, label: string, value: string): void {
  const dt = document.createElement("dt");
  dt.textContent = label;
  const dd = document.createElement("dd");
  const code = document.createElement("code");
  code.textContent = value;
  dd.appendChild(code);
  list.appendChild(dt);
  list.appendChild(dd);
}

/**
 * Ticks EL with the footer turn clock's own reading of the time since
 * STARTED_MS: the one reading every counting arm of the column shows.
 */
export function tickElapsed(el: HTMLElement, sc: SidebarContext, startedMs: number): void {
  tickPaint(sc, (nowMs) => {
    el.textContent = liveElapsedReading(startedMs, nowMs);
  });
}

/**
 * Paint an age now and on every tick, through the SHARED ticker. Every arm
 * draws the bare age (owner request, 2026-10-11: no "merged " prefix), a
 * merged row's too (A17: the standard row), so the column's position in the
 * band says what the age counts from.
 */
function tickAge(host: HTMLElement, sc: SidebarContext, atMs: number): void {
  tickPaint(sc, (nowMs) => {
    host.textContent = formatTickedAge(nowMs - atMs);
  });
}

/** Whether MERGED_AT_MS falls on the same LOCAL calendar date as NOW_MS. */
export function mergedToday(mergedAtMs: number, nowMs: number): boolean {
  return sameLocalDate(mergedAtMs, nowMs);
}
