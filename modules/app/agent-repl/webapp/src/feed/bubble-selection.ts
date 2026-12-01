/**
 * bubble-selection — A CLICK SELECTS A ROOT-FEED PROMPT OR RESPONSE BUBBLE, AND
 * THE SELECTION IS ITS EXPANSION (owner ruling, 2026-10-01).
 *
 * The DAEMON owns the selection (`SelectResponse`, endpoint_select_response.
 * proto) and decides which rows can be selected: it stamps
 * `FeedRow.selectable` on landed root-feed prompts and response bubbles. This
 * module is the webapp's whole share of it:
 *
 *   - which root-feed rows the selection GOVERNS: their bubble never expands
 *     or collapses on a click of its own (`SELECTION_GOVERNED_ATTRIBUTE`), and
 *     which of those the daemon says can be selected right now
 *     (`SELECTABLE_ATTRIBUTE`);
 *   - the click: a selectable bubble asks the daemon to select it, and a
 *     governed bubble that has not landed does nothing. A click on the
 *     SELECTED bubble asks the same; the daemon, the selection's one holder,
 *     answers it by deselecting. THE READER'S CLICK NEVER MOVES THE FEED: the
 *     daemon's push for a click says `hold` (a selection's
 *     `FeedSelectionRowViewport.hold`, a deselection's `none.hold`), and
 *     `applySelection` holds the clicked bubble still while it expands or
 *     collapses. A selection stepped from Emacs says `center` instead;
 *   - the click's requests, sent through the one `SelectFeedRow` call the
 *     webapp makes (`selectFeedRow`, select-feed-row.ts).
 *
 * A THINKING BUBBLE AND AN INTERIM RESPONSE ARE NOT GOVERNED (owner
 * specification, 2026-10-14, extended to the interim the same day): a click on
 * either only EXPANDS it, through the feed's ordinary click-to-expand, with no
 * selection, no selection mark and nothing a selection triggers. The daemon
 * never stamps either selectable. Its row instead wears
 * `OUT_OF_VIEW_COLLAPSE_ATTRIBUTE`, so the expansion closes again once the
 * bubble is scrolled wholly out of view, as the selection's did.
 *
 * Nothing here expands or marks a bubble. The daemon's FeedSelection push does,
 * through `applySelection` (feed-view.ts): selected and expanded are one state,
 * so a bubble is expanded exactly while it is the selection. Which arm a click
 * lands as (a final response, a rollback prompt, any other bubble) is the
 * daemon's to decide.
 */
import type { FeedRow } from "../../../proto/gen/ts/frontend/v1/feed_pb";
import { CLICK_THROUGH_SELECTOR } from "../expand.js";
import { isInterimResponse } from "./cards/response.js";
import { createLogger } from "../log.js";
import type { AppContext } from "../rpc/context.js";
import { guardMalformed } from "../rpc/guard.js";
import { selectedText } from "../selection.js";
import { unreachableArm } from "../rpc/strict.js";
import { selectFeedRow } from "./select-feed-row.js";
import { ANSWER_PROMPT_ATTRIBUTE, LABEL_LINK_CLASS } from "./entries.js";
import { ENTRY_ATTRIBUTE, ENTRY_CLASS, ENTRY_LABEL_CLASS } from "./entry-tree.js";
import { TREE_CLASS, TREE_LABEL_ATTRIBUTE, TREE_LINE_CLASS, TREE_NODE_ATTRIBUTE } from "../metaprompt-tree.js";
import { boxesOverLine, lengthInLine, nodeBoxedAt, xInLine, type LengthResolver } from "./subtree-box.js";
import { feedRowId, feedRowOf } from "./row-id.js";

const log = createLogger("webapp.feed.bubble-selection");

/** The attribute a root-feed row wears while the selection owns its bubble's expansion. */
export const SELECTION_GOVERNED_ATTRIBUTE = "data-selection-governed";

/** The attribute a governed row wears while the daemon says it can be selected. */
export const SELECTABLE_ATTRIBUTE = "data-selectable";

/**
 * The attribute a root-feed row whose bubble EXPANDS ON ITS OWN CLICK wears: a
 * click expands its bubble, and the expansion closes once the bubble is wholly
 * out of view (feed.ts, out-of-view-collapse.ts).
 */
export const OUT_OF_VIEW_COLLAPSE_ATTRIBUTE = "data-collapses-out-of-view";

/**
 * Whether ROW's bubble expands on a click of its own instead of being
 * selected: a thinking bubble (a response the daemon flags `thinking`) or an
 * interim response (`isInterimResponse`, the predicate its one-line cap and
 * its fill are drawn by).
 */
export function expandsOnOwnClick(row: FeedRow): boolean {
  if (row.row.case !== "activity" || row.row.value.unit.case !== "response") return false;
  const response = row.row.value.unit.value;
  return response.thinking || isInterimResponse(response);
}

/**
 * Whether ROW's bubble is one the selection governs on the root feed: a user
 * prompt, an agent prompt, or a response bubble that does not expand on its
 * own click (`expandsOnOwnClick`), whatever its state. The daemon's
 * `selectable` stamp says which of them can be selected NOW; this says which
 * never expand on a click of their own, so a response still arriving is not
 * expandable either. A thinking bubble or an interim response expands on a
 * click of its own and is never selected.
 */
export function isSelectionGoverned(row: FeedRow): boolean {
  switch (row.row.case) {
    case "userPrompt":
    case "agentPrompt":
      return true;
    case "activity":
      return row.row.value.unit.case === "response" && !expandsOnOwnClick(row);
    default:
      return false;
  }
}

/**
 * State the selection attributes on a ROOT-feed row's element: governed by
 * kind, selectable by the daemon's stamp, and the out-of-view collapse the
 * click expansion of a root bubble that expands on its own click takes
 * instead. A row of any other feed
 * carries none of them, because only the root feed's bubbles can be selected.
 */
export function stampSelection(el: HTMLElement, row: FeedRow, root: boolean): void {
  const governed = root && isSelectionGoverned(row);
  el.toggleAttribute(SELECTION_GOVERNED_ATTRIBUTE, governed);
  el.toggleAttribute(SELECTABLE_ATTRIBUTE, governed && row.selectable !== undefined);
  el.toggleAttribute(OUT_OF_VIEW_COLLAPSE_ATTRIBUTE, root && expandsOnOwnClick(row));
}

/**
 * The governed row a click at TARGET lands in, or null. The innermost row wins,
 * so a click inside a bubble's sub-feed belongs to that sub-feed's row, which
 * is never governed.
 */
export function governedRowAt(target: EventTarget | null, host: HTMLElement): HTMLElement | null {
  if (!(target instanceof Element) || !host.contains(target)) return null;
  const row = feedRowOf<HTMLElement>(target);
  if (row === null || !host.contains(row)) return null;
  return row.hasAttribute(SELECTION_GOVERNED_ATTRIBUTE) ? row : null;
}

/** Whether ROW draws a response, the one unit whose tree a hover boxes and a click answers. */
export function isResponseRow(row: HTMLElement): boolean {
  return row.getAttribute("data-unit") === "response";
}

/**
 * The tree line TARGET is on, inside the governed ROW, or null: a line drawing
 * a node, in a drawn tree, of a response the daemon says can be selected.
 */
export function branchLineAt(row: HTMLElement, target: Element): HTMLElement | null {
  if (!isResponseRow(row) || !row.hasAttribute(SELECTABLE_ATTRIBUTE)) return null;
  const line = target.closest<HTMLElement>(`.${TREE_CLASS} .${TREE_LINE_CLASS}[${TREE_NODE_ATTRIBUTE}]`);
  return line === null || !row.contains(line) ? null : line;
}

/**
 * The node of a response's tree the pointer at CLIENT_X on TARGET boxes,
 * inside the governed ROW, or null. What a hover boxes (branch-hover.ts) and
 * a click answers.
 * THE AREA THAT BOXES A NODE IS THE BOX IT DRAWS (owner request, 2026-10-28):
 * on a tree line (`branchLineAt`), the node is the deepest of the line's own
 * node and the nodes above it whose box covers the pointer (subtree-box.ts
 * `nodeBoxedAt`), so the pointer on a line's rails or past its box's right
 * edge boxes nothing there, or the enclosing node whose box it is in.
 */
export function branchAt(
  row: HTMLElement,
  target: Element,
  clientX: number,
  resolve: LengthResolver = lengthInLine,
): { line: HTMLElement; label: string } | null {
  const line = branchLineAt(row, target);
  if (line === null) return null;
  const label = nodeBoxedAt(boxesOverLine(line, resolve), xInLine(line, clientX));
  return label === null ? null : { line, label };
}

/** What a click on a governed bubble asks of the daemon. */
export type BubbleClick =
  | { case: "select"; row: string }
  | { case: "answer"; prompt: string; label: string }
  | { case: "entry"; row: string; label: string }
  | { case: "branch"; row: string; label: string }
  | { case: "ignore"; reason: "not-landed" | "interactive" | "text-selection" | "outside-bubble" };

/**
 * The whole click decision for a governed ROW. A click on a link or a control
 * belongs to it, and a click that ends a text highlight is a selection
 * gesture; a click on the row's own wrapper, outside its bubble, selects
 * nothing; a row the daemon has not made selectable yet does nothing; any
 * selectable row, the selected one included, is sent as selected (the daemon
 * toggles the selected one off).
 */
export function bubbleClick(opts: {
  row: HTMLElement;
  target: Element;
  selectedText: string;
  /** The pointer's viewport x, which decides the node a branch click answers (`branchAt`). */
  clientX: number;
  resolve?: LengthResolver;
}): BubbleClick {
  // THE ROW'S FULL-WIDTH WRAPPER IS NOT THE BUBBLE: a click beside a narrower
  // bubble lands on the wrapper itself and selects nothing (the feed background,
  // background-click.ts, clears the selection instead).
  if (opts.target === opts.row) return { case: "ignore", reason: "outside-bubble" };
  if (opts.target.closest(CLICK_THROUGH_SELECTOR) !== null) return { case: "ignore", reason: "interactive" };
  if (opts.selectedText.trim() !== "") return { case: "ignore", reason: "text-selection" };
  // A LINKED LABEL SELECTS THE PROMPT THAT ANSWERED IT, not the response it is
  // drawn in (entries.ts).
  const linked = opts.target.closest<HTMLElement>(`.${LABEL_LINK_CLASS}`);
  if (linked !== null) {
    return {
      case: "answer",
      prompt: linked.getAttribute(ANSWER_PROMPT_ATTRIBUTE) ?? "",
      label: linked.getAttribute(TREE_LABEL_ATTRIBUTE) ?? "",
    };
  }
  if (!opts.row.hasAttribute(SELECTABLE_ATTRIBUTE)) return { case: "ignore", reason: "not-landed" };
  const row = feedRowId(opts.row) ?? "";
  // AN ENTRY'S LABEL REVEALS THE NODE IT ANSWERS: the response is selected,
  // and the node is boxed with its subtree (revealed-node.ts).
  if (opts.target.closest(`.${ENTRY_LABEL_CLASS}`) !== null) {
    const entry = opts.target.closest<HTMLElement>(`.${ENTRY_CLASS}`);
    return { case: "entry", row, label: entry?.getAttribute(ENTRY_ATTRIBUTE) ?? "" };
  }
  // A RESPONSE'S BRANCH IS ANSWERED: Emacs opens a blank entry answering the
  // node in the composer (branch-hover.ts). The daemon also selects the
  // response when it is not the newest final one, so the next prompt replies
  // to it.
  const branch = branchAt(opts.row, opts.target, opts.clientX, opts.resolve);
  if (branch !== null) return { case: "branch", row, label: branch.label };
  return { case: "select", row };
}

/** Arm click-to-select on the root feed HOST. Answers the uninstall. */
export function installBubbleSelect(
  host: HTMLElement,
  ctx: AppContext,
  selection: () => string = () => selectedText(),
  resolve: LengthResolver = lengthInLine,
): () => void {
  const onClick = (event: MouseEvent): void => {
    const row = governedRowAt(event.target, host);
    if (row === null || !(event.target instanceof Element)) return;
    const click = bubbleClick({ row, target: event.target, selectedText: selection(), clientX: event.clientX, resolve });
    switch (click.case) {
      case "ignore":
        log.debug("a click on a governed bubble selects nothing", {
          operation: "feed.bubble-click-ignored",
          context: { row: feedRowId(row) ?? "unset", reason: click.reason },
        });
        return;
      case "select":
        log.info("a click on a bubble selects it", {
          operation: "feed.bubble-click-select",
          context: { row: click.row },
        });
        void guardMalformed(
          ctx,
          "feed.selection-select",
          selectFeedRow(ctx, { case: "bubble", value: { row: { value: click.row } } }, SELECT_REQUEST),
        );
        return;
      case "answer":
        log.info("a click on a linked label selects the prompt that answered it", {
          operation: "feed.label-click-answer",
          context: { prompt: click.prompt, label: click.label },
        });
        void guardMalformed(
          ctx,
          "feed.selection-answer",
          selectFeedRow(ctx, { case: "answer", value: { row: { value: click.prompt }, label: click.label } }, ANSWER_REQUEST),
        );
        return;
      case "entry":
        log.info("a click on a prompt's entry selects the response it answers, revealing the node", {
          operation: "feed.entry-click",
          context: { row: click.row, label: click.label },
        });
        void guardMalformed(
          ctx,
          "feed.selection-entry",
          selectFeedRow(ctx, { case: "entry", value: { row: { value: click.row }, label: click.label } }, ENTRY_REQUEST),
        );
        return;
      case "branch":
        log.info("a click on a response's branch asks for an entry answering the node", {
          operation: "feed.branch-click",
          context: { row: click.row, label: click.label },
        });
        void guardMalformed(
          ctx,
          "feed.selection-branch",
          selectFeedRow(ctx, { case: "branch", value: { row: { value: click.row }, label: click.label } }, BRANCH_REQUEST),
        );
        return;
      default: {
        const other: { case: string } = click;
        return unreachableArm("BubbleClick", other.case);
      }
    }
  };
  host.addEventListener("click", onClick);
  return () => {
    host.removeEventListener("click", onClick);
  };
}

/** What the chip's `request` evidence names a click's selection (or deselection) as. */
export const SELECT_REQUEST = "select the clicked bubble";

/** What the chip's `request` evidence names a linked label's click as. */
export const ANSWER_REQUEST = "show the prompt that answered the clicked label";

/** What the chip's `request` evidence names an entry's click as. */
export const ENTRY_REQUEST = "show the response node the clicked entry answers";

/** What the chip's `request` evidence names a response branch's click as. */
export const BRANCH_REQUEST = "answer the clicked branch";
