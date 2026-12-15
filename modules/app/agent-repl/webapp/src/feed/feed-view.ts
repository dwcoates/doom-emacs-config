/**
 * feed-view — the FeedController: ONE feed's rows, its DOM, its page walk.
 *
 * There is one of these per OPEN feed — the root feed while the view is up,
 * and one per expanded bubble — and they are the same class, because a bubble
 * IS a feed. The only thing a caller varies is which body renderer lays the
 * rows out and which head a bubble row wears.
 *
 * WHAT IT OWNS
 *  - THE ORDER, keyed by `FeedId.value` and PLACED BY `FeedRow.order` — the
 *    daemon's opaque key for where the row belongs, never when it arrived
 *    (owner ruling, 2026-09-27: a late row lands where it would have been had
 *    it not been late). Every new row, from a page or a push, is inserted at
 *    its key's position by a binary search over the held rows' keys
 *    (`positionOf`); a push of a known id REPLACES that row in place (which is
 *    how a response grows and how a settled card lands) and never moves it. A
 *    pushed row whose key sorts before every held row while older pages remain
 *    belongs to unloaded history: it is not drawn, and the walk brings it in its
 *    place. Nothing is accumulated across pushes — a row is replaced whole,
 *    never merged.
 *  - THE ELEMENTS. Each row gets one `<article>` of chrome that outlives its
 *    body: the body is redrawn on each push while the chrome, the nesting slot
 *    and (for a bubble) the open sub-feed inside it survive.
 *  - THE WALK. `has_more` shows the load-more control, `at_start` hides it, and
 *    a prepend is anchored so the reader is not moved by content arriving above
 *    them. The control loads its page when it scrolls into view, and shows a
 *    spinner while a walk is in flight (walk-control.ts).
 *
 * WHAT IT DOES NOT OWN. It draws no card itself beyond the four row kinds the
 * feed core is responsible for; every other arm goes to an injected renderer,
 * and a bubble's expansion is bubble.ts's.
 *
 * A MALFORMED ROW COSTS THAT ROW. The renderer's refusal is caught per row: the
 * row draws as a placeholder naming the path, the failure is reported once, and
 * the rest of the feed goes on working — a feed that blanks itself because one
 * card was unreadable would lose the reader everything, including the evidence.
 */
import { sameOptional } from "../rpc/optional-equal.js";
import { drawFeedEarlierSteps } from "./rows/earlier-steps.js";
import {
  FEED_LOAD_MORE_LABEL,
  createWalkFaces,
  drawWalkControl,
} from "./walk-control.js";
import type { Control } from "../control.js";
import { createLogger } from "../log.js";
import { nextFrame } from "../frame.js";
import { createListeners } from "../listeners.js";
import { SELECTED_ROW_ATTRIBUTE, syncSelectedEntry } from "./selected-entry.js";
import type { SelectionVisibility } from "./selection-visibility.js";
import {
  applyExpanded,
  cappedSectionsOf,
  carryExpanded,
  collapseSection,
  expandSection,
  isExpanded,
  retainRows,
  snapshotExpanded,
  type AfterToggle,
} from "../expand.js";
import {
  SELECTION_GOVERNED_ATTRIBUTE,
  stampSelection,
} from "./bubble-selection.js";
import { BUBBLE_SCROLL_CLASS } from "./bubble-scroll.js";
import { revealInBubbles } from "./node-reveal.js";
import { subtreeSpan } from "./subtree-box.js";
import { TREE_CLASS } from "../metaprompt-tree.js";
import { BUBBLE_CLASS } from "../bubble/draw.js";
import { recordRowHover } from "./hover-stamp.js";
import { MalformedView, isMalformedView } from "../rpc/malformed.js";
import { requireCase, requireMessage, unreachableArm } from "../rpc/strict.js";
import { callUnary, isPlannedRefusal } from "../rpc/unary.js";
import { reportClientFailure } from "../rpc/link.js";
import { assertNoUnknownFields } from "../rpc/strict.js";
import { LoadFeedThroughResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_load_feed_through_pb.js";
import { ConnectError } from "@connectrpc/connect";
import { guardMalformed } from "../rpc/guard.js";
import { frameUndecodable } from "../failure/sink.js";
import { TOPBAR_TONES, toneClass, type Color } from "../vocab.js";
import { centerTarget, elementsSpan, type ScrollPosition, type TailFollow, type VerticalSpan, type WalkHold } from "../scroll.js";
import type { AppContext } from "../rpc/context.js";
import { clone, create, equals } from "@bufbuild/protobuf";
import { FeedResumeSchema, type FeedResume, type OpenFeedResponse, type OpenFeedResumed } from "../../../proto/gen/ts/agentrepl/v1/endpoint_open_feed_pb";
import {
  FeedHoverStampSchema,
  FeedRowSchema,
  type FeedBreadcrumb,
  type FeedId,
  type FeedPage,
  type FeedPageError,
  type FeedPageSuccess,
  type FeedPeerMessage,
  type FeedSelection,
  type FeedTurnActivity,
  type FeedRow,
  type FeedRowOrder,
} from "../../../proto/gen/ts/frontend/v1/feed_pb";
import {
  GetFeedPageResponseSchema,
  type GetFeedPageResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_get_feed_page_pb";
import { buildGetFeedPageRequest, buildLoadFeedThroughRequest, type FeedPageAsk } from "./requests.js";
import { armName } from "./renderers.js";
import type {
  BubbleBodyRenderer,
  Handle,
  RowArrival,
  RowContext,
  RowRenderers,
  SubfeedView,
} from "./renderers.js";
import { replaceTicking, stopClocks, stopTicking } from "./ticking.js";
import { isMergeBubble } from "./merge-bubble.js";
import { keepScrolled } from "./keep-scroll.js";
import { drawFeedUserPrompt } from "./rows/user-prompt.js";
import { userPromptDrawn } from "../prompt-echo.js";
import { drawFeedAgentPrompt } from "./rows/agent-prompt.js";
import { drawFeedPeerMessage } from "./rows/peer-message.js";
import { requireRowId, withCardQuestion } from "./response-question.js";
import { drawFeedSubagentHandback } from "./rows/subagent-handback.js";
import { drawFeedMergeHandback } from "./rows/merge-handback.js";
import { drawFeedTurnEnded } from "./rows/turn-ended.js";
import {
  drawFeedSessionSeparation,
  separationBoundsFeed,
  separationEndsHistory,
} from "./rows/separation.js";
import { drawFeedMergeTabRow } from "./merge/tab-row.js";
import { glideSentPrompt } from "./send-glide.js";
import { isOwnTurn } from "../composer/own-turns.js";
import { childrenMatching, queryAll } from "../dom.js";
import { entryLines, flashEntryOncePainted } from "./entries.js";
import { FEED_BODY_CLASS, FEED_ROW_ATTRIBUTE, feedRowId } from "./row-id.js";
import { applyRevealedNode } from "./revealed-node.js";

const log = createLogger("webapp.feed.feed-view");

/** A peer message wears the question control every bubble does, at its top right (it has no copy control). */
const drawPeerMessageWithQuestion = withCardQuestion((msg: FeedPeerMessage, rc: RowContext) =>
  drawFeedPeerMessage(msg, rc.previous),
);

/** The row a new row is inserted above, sampled before the insert. */
interface InsertSample {
  id: string;
  element: HTMLElement;
  /** The scroll box's top edge. */
  boxTop: number;
  /** The row's top edge before the insert. */
  top: number;
}

/** A bubble, as the controller holds it: an element plus its own lifecycle. */
export interface BubbleLike extends Handle {
  /** The element that goes in the row's body slot. */
  readonly element: HTMLElement;
  /** Redraw the head from a re-pushed row, leaving the fold alone. */
  update(row: FeedRow): void;
  /** Open the sub-feed if it is not open. Answers whether it is open now. */
  expand(): Promise<boolean>;
  /** Whether the sub-feed is open right now. */
  isExpanded(): boolean;
  /**
   * Whether the sub-feed is open right now BECAUSE THE READER LEFT IT OPEN:
   * the reader toggled this bubble on this page, and it stands open.
   */
  isHeldOpenByReader(): boolean;
  /**
   * Close the sub-feed through the bubble's one collapse, as a head click
   * does. A bubble that is not open is left as it is.
   */
  collapse(): void;
  /** The sub-feed's controller, once it has been opened at least once. */
  child(): FeedController | null;
}

/** Builds the bubble for a bubble-shaped row. Injected, to avoid a cycle. */
export type BubbleFactory = (row: FeedRow, rc: RowContext) => BubbleLike;

export interface FeedControllerOptions {
  ctx: AppContext;
  /** The element this feed draws into. */
  host: HTMLElement;
  /** This feed's address: the root feed, or the bubble row's own id. */
  feed: FeedId | "root";
  renderers: RowRenderers;
  /** How the rows are laid out — the default body, or the merge tab strip. */
  body: BubbleBodyRenderer;
  readonly revealRow: (id: FeedId) => Promise<boolean>;
  bubble: BubbleFactory;
  /**
   * The row context the BODY renderer is handed. A bubble passes its own
   * bubble row's context; the root feed passes a context standing for the feed
   * itself, which is not a row.
   */
  bodyContext: RowContext;
  /** The bubble's own composer slot, when this build mounts one (R7). */
  composerSlot?: HTMLElement;
  /**
   * The page's scroll box and tail owner. Root feed only. The box's own rect is
   * read to tell whether a collapsing row lies above the viewport.
   */
  scroll?: {
    box: ScrollPosition & Pick<Element, "getBoundingClientRect">;
    tail: TailFollow;
    /** Holds the box still while an older page loads (`createWalkHold`). */
    hold: WalkHold;
  };
  /**
   * Runs after the selection expands or collapses a governed bubble's box
   * (`applySelection`), with the box and the state it landed in, so the host
   * re-measures what it draws exactly as it does after a click's toggle.
   */
  onSelectionExpand?: AfterToggle;
  /**
   * The watch that reports the selected row leaving the viewport
   * (selection-visibility.ts). Root feed only; absent where the feed has no
   * scroll box (a fixture) or the environment ships no `IntersectionObserver`.
   */
  selectionVisibility?: SelectionVisibility;
}

/** One row, as the controller holds it. */
interface RowState {
  row: FeedRow;
  /**
   * The row's `FeedRow.order` key. FIXED once placed: a later push carrying
   * another key is a daemon invariant violation, logged, and never moves the
   * row (`keepKey`) — except the one move a PINNED row makes when it settles
   * (`settlesPinned`).
   */
  key: string;
  element: HTMLElement;
  body: HTMLElement | null;
  bubble: BubbleLike | null;
  /** Whether the message changed since the body was last drawn. */
  dirty: boolean;
  /** How the row first entered this feed (RowContext.arrival). */
  readonly arrival: RowArrival;
}

/** How a `LoadFeedThrough` walk ended: the target is loaded, or it is not. */
export type LoadThroughOutcome = "reached" | "failed";

export interface FeedController extends Handle {
  readonly element: HTMLElement;
  /** Paint a page: the newest page from OpenFeed, or an older one prepended. */
  applyPage(page: FeedPage, placement: "replace" | "prepend"): void;
  /**
   * Whether older pages remain unloaded above the oldest held row (the last
   * page's edge). False until a page has landed.
   */
  hasMoreHistory(): boolean;
  /**
   * Bring TARGET into the loaded pages through `LoadFeedThrough`, prepending
   * each streamed page as `loadOlder` prepends its `next` page. The
   * "load previous page" control is disabled for the whole walk. A failure is logged here and
   * leaves every page already applied in place; the daemon, not this end,
   * words it in the footer.
   */
  loadThrough(target: FeedId): Promise<LoadThroughOutcome>;
  /**
   * Free every row older than the feed's newest daemon page, for a page the
   * host stopped showing (`unshown-trim.ts`). The newest page's oldest row is
   * learned from the daemon, and every row sorting at or after it — rows
   * pushed meanwhile included — stays. Runs in the walk queue, after any
   * older page or walk to a row already asked for.
   */
  freeOlderThanNewestPage(): Promise<void>;
  /** One live upsert. */
  upsert(row: FeedRow): void;
  /**
   * What this feed holds, for a reopen to resume from (agentrepl.v1.FeedResume):
   * every row it drew, at the revision it drew it. Undefined until a page has
   * been placed, so a first open asks for the whole newest page.
   */
  resume(): FeedResume | undefined;
  /**
   * Apply a resumed open's answer (OpenFeedSuccess.resumed): place each row it
   * carries among the rows held, as a push is placed, and drop each held row
   * the newest page no longer names. Nothing is replaced, so an answer that
   * finds nothing newer draws nothing and moves nothing.
   */
  applyResumed(page: FeedPage, resumed: OpenFeedResumed): void;
  /**
   * Apply an OpenFeed answer, whichever it is: a resumed open's answer
   * (RESUMED set) is placed among the rows held (`applyResumed`), a first
   * open's whole page replaces them (`applyPage`).
   */
  applyOpened(page: FeedPage, resumed: OpenFeedResumed | undefined): void;
  /**
   * Reopen this feed from the rows it holds, as ONE STEP OF THE WALK QUEUE
   * (`serializeWalk`): OPEN is handed `resume()` once every walk already
   * queued has landed, and its answer, when a success, is applied
   * (`applyOpened`) before any walk asked meanwhile runs. So a walk never
   * pages above a key a predecessor daemon placed while its successor's
   * resume, which may place the row at another key, is still in flight
   * (2026-12-03: a "load previous page" raced a resume and logged the
   * resumed row's new key as a broken order invariant). Answers what OPEN
   * answered; null when OPEN gave up before an answer.
   */
  reopen(open: (resume: FeedResume | undefined) => Promise<OpenFeedResponse | null>): Promise<OpenFeedResponse | null>;
  /**
   * Apply the daemon's feed selection: mark the selected row (a final response
   * or a prompt), center-scroll it, and suppress tail-follow while a row is
   * selected — returning to the bottom, or staying put, when it ends.
   */
  applySelection(selection: FeedSelection): void;
  /** Whether the daemon's last pushed selection names a row. */
  selectionActive(): boolean;
  rows(): readonly FeedRow[];
  breadcrumbs(): readonly FeedBreadcrumb[];
  onChange(fn: () => void): () => void;
  drawRow(row: FeedRow): HTMLElement;
  findRowElement(id: FeedId): HTMLElement | null;
  /** The bubbles on this feed, for the reveal walk. */
  bubbles(): readonly BubbleLike[];
  /** The view a body renderer draws from. */
  view(): SubfeedView;
}

/** The arms of `FeedSelection.selection` that select a row (every arm but `none`). */
type SelectedArm = Exclude<
  NonNullable<FeedSelection["selection"]["case"]>,
  "none"
>;

/** The message each selected arm's row is read from, for a malformed report's path. */
const SELECTION_ARM_MESSAGE = {
  response: "FeedSelectionResponse",
  prompt: "FeedSelectionPrompt",
  bubble: "FeedSelectionBubble",
} as const;

export { FEED_LOAD_MORE_LABEL };

/** Build a controller for ONE feed and draw its shell into the host. */
export function createFeedController(
  opts: FeedControllerOptions,
): FeedController {
  const order: string[] = [];
  const states = new Map<string, RowState>();
  const listeners = createListeners();
  let crumbs: readonly FeedBreadcrumb[] = [];
  let disposed = false;
  // THE READER'S FOLDS ACROSS A PAGE REPLACE. A replace rebuilds every row from
  // scratch, so `carryExpanded`'s previous element is gone; this is the
  // per-row-id snapshot taken just before the teardown and spent on each row's
  // first draw after it (see `applyPage` and `carryForRow`).
  let carriedFolds = new Map<string, string[]>();
  // WHETHER THIS FEED HAS PAINTED A PAGE YET. Its first replace is the feed's
  // initial PLACEMENT; every later one is a re-open (`replaceRestore`).
  let placed = false;
  // THE FEED'S SELECTION, as last applied: the selected row's id (null while
  // nothing is selected), so a re-push of the same state moves nothing.
  let selectedRow: string | null = null;
  // THE WALK'S EDGE, as the last page stated it: whether older pages remain
  // unloaded above the oldest held row. Null until the first page lands. It is
  // what decides whether a pushed row sorting before every held row is drawn
  // (the feed is at its start) or left to the walk (unloaded history).
  let walkEdge: "hasMore" | "atStart" | null = null;
  // THE LoadFeedThrough WALKS IN FLIGHT: serialized through `throughTail`, and
  // the "load previous page" control stays disabled while `throughRunning`
  // is above zero.
  let throughTail: Promise<unknown> = Promise.resolve();
  let throughRunning = 0;
  // THE RE-ANCHORS IN FLIGHT (reanchorAtCompaction): "load previous page"
  // stays disabled while one runs, so the old walk is never continued.
  let reanchoring = 0;
  // THE OLDER-PAGE WALKS ASKED FOR AND NOT YET LANDED (walkOlder): counted from
  // the ask, not from when the queued step starts, so every face of the walk
  // is disabled the moment one is asked for and a second sighting in the same
  // moment cannot queue a second page.
  let olderPending = 0;

  opts.host.setAttribute(
    "data-feed",
    opts.feed === "root" ? "root" : opts.feed.value,
  );

  const loadMore = drawWalkControl();

  const errorSlot = document.createElement("div");
  errorSlot.className = "feed-page-error-slot";

  const bodyMount = document.createElement("div");
  bodyMount.className = FEED_BODY_CLASS;

  // THE WALK CONTROL IS PRESENT ONLY WHEN THERE IS A WALK. A feed that has
  // reached its start offers no way back further, and an inert control the
  // reader can see is a promise the feed cannot keep — so it is ATTACHED on
  // `has_more` and detached otherwise, never merely hidden.
  opts.host.append(errorSlot, bodyMount);

  // THE EMPTY-FEED PROMPT: a root feed whose first page arrived with no rows
  // has never emitted anything, so it says what the reader does next. It is
  // ATTACHED only while that holds (never merely hidden), and never before a
  // page arrived, so a feed still loading does not claim to be empty.
  const emptyPrompt = document.createElement("div");
  emptyPrompt.className = "feed-empty-prompt";
  emptyPrompt.textContent = "Send a prompt";
  let pageArrived = false;

  const controller: FeedController = {
    element: opts.host,
    applyPage,
    hasMoreHistory: () => walkEdge === "hasMore",
    loadThrough,
    freeOlderThanNewestPage: () => serializeWalk(freeBelowNewestPage),
    upsert,
    resume,
    applyResumed,
    applyOpened,
    reopen: (open) => serializeWalk(() => reopenStep(open)),
    applySelection,
    selectionActive: () => selectedRow !== null,
    rows,
    breadcrumbs: () => crumbs,
    onChange,
    drawRow,
    findRowElement,
    bubbles,
    view: () => subfeed,
    dispose,
  };

  const rowContextFor = (row: FeedRow, arrival: RowArrival, previous?: HTMLElement): RowContext => ({
    ctx: opts.ctx,
    feed: opts.feed,
    row,
    arrival,
    revealRow: opts.revealRow,
    previous,
    findRowElement,
  });

  const subfeed: SubfeedView = {
    rows,
    onChange,
    drawRow,
    breadcrumbs: () => crumbs,
    composerSlot: opts.composerSlot,
  };

  loadMore.addEventListener("click", () => {
    walkOlder(loadMore, "feed.load-older");
  });
  // EVERY FACE OF THE WALK LOADS ITS PAGE ON SIGHT (walk-control.ts): the
  // control above and each turn's earlier-steps indicator. Scrolling one into
  // view clicks it, and a landed page rearms the watch.
  const walkFaces = createWalkFaces(feedName());
  walkFaces.add(loadMore);

  const bodyHandle = opts.body(bodyMount, subfeed, opts.bodyContext);

  return controller;

  // ---- the row store ----------------------------------------------------

  function rows(): readonly FeedRow[] {
    return order.map((id) => heldState(id).row);
  }

  function onChange(fn: () => void): () => void {
    return listeners.add(fn);
  }

  function syncEmptyPrompt(): void {
    const empty = opts.feed === "root" && pageArrived && order.length === 0;
    if (empty) opts.host.append(emptyPrompt);
    else emptyPrompt.remove();
  }

  function announce(): void {
    syncEmptyPrompt();
    listeners.notify();
    markLatestPrompt();
    stopEndedTurns();
    followTail();
  }

  /**
   * THE BACKSTOP: every timer in a turn stops when the turn ends.
   *
   * A card is meant to stop its own clock the moment its unit settles, and a
   * replace site is meant to stop the element it discards. This runs AFTER the
   * listeners have redrawn, and sweeps whatever those two missed: once a turn
   * has a `turn_ended` row on the page, nothing inside that turn's rows is
   * still counting, because nothing in a finished turn can still be running.
   *
   * WORK CLOCKS ONLY. A PRESENT clock (`tickWhileShown`) — a response's
   * "5m 30s ago" — reads the reader's now against a fixed instant, stays true
   * after the turn ends, and keeps counting until its row is discarded.
   *
   * THE TURN'S OWN END ROW IS EXEMPT. Its retry countdown is a clock about
   * what happens NEXT, not about the work that just stopped, and it stops
   * itself when it expires.
   *
   * A stop here is a DEFECT SIGNAL, not routine housekeeping — the card that
   * needed it failed the first rule — so it is recorded with the rows it
   * stopped, which is what makes that card findable afterwards.
   */
  function stopEndedTurns(): void {
    const ended = new Set<string>();
    for (const state of states.values()) {
      if (state.row.row.case !== "turnEnded") continue;
      const turn = state.row.turn;
      if (turn !== undefined) ended.add(turn.value);
    }
    if (ended.size === 0) return;
    const stopped: string[] = [];
    for (const state of states.values()) {
      if (state.row.row.case === "turnEnded") continue;
      const turn = state.row.turn;
      if (turn === undefined || !ended.has(turn.value)) continue;
      // CLOCKS ONLY: the row stays on screen, so its measurers (a bubble's or a
      // title's "more below", bubble-more.ts) keep measuring.
      if (stopClocks(state.element) === 0) continue;
      stopped.push(requireMessage(state.row.id, "FeedRow.id").value);
    }
    if (stopped.length === 0) return;
    log.debug(
      "a turn ended with clocks still running; the backstop stopped them",
      {
        operation: "feed.turn-end-stopped-clocks",
        context: {
          feed: feedName(),
          turns: [...ended].join(","),
          rows: stopped.join(","),
        },
      },
    );
  }

  /**
   * Paint a page.
   *
   * REPLACE is the newest page (an open, or a re-open on re-expand): the feed's
   * rows become this page's rows, and the feed then parks at its tail
   * (`placeAfterReplace`). PREPEND is the walk into the past: older rows land
   * above what is already there, and the view shifts by exactly the height that
   * grew above it, so the reader stays on what they were reading
   * (`keepPlaceAbovePrepend`).
   */
  function applyPage(page: FeedPage, placement: "replace" | "prepend"): void {
    const result = requireCase(page.result, "FeedPage.result");
    let keptOpen: readonly string[] = [];
    log.debug("applying a {placement} page as {case}", {
      operation: "feed.apply-page",
      context: { feed: feedName(), arm: result.case },
    }, { placement, case: result.case });
    switch (result.case) {
      case "success": {
        // EVERY ROW'S KEY IS READ BEFORE ANYTHING CHANGES: a page with one row
        // the daemon did not place is refused whole, and the rows already on
        // screen stay as they were rather than giving way to half a page.
        const incoming = result.value.rows;
        const keys = incoming.map(orderKeyOf);
        replaceTicking(errorSlot);
        applyEdge(result.value);
        crumbs = requireMessage(
          result.value.breadcrumbs,
          "FeedPageSuccess.breadcrumbs",
        ).crumbs;
        // THE ROWS THE PAGE'S LOADS RETIRED GO BEFORE ITS ROWS ARE PLACED
        // (FeedPageSuccess.removed): a turn's earlier-steps row whose steps
        // this page loaded never stands over them, so its face never asks for
        // another page. The tail's own removal of it then finds nothing.
        for (const removed of result.value.removed) remove(removed.value);
        const above = placement === "prepend" ? sampleFirstRow() : null;
        if (placement === "replace") {
          // OWNER RULING (2026-09-18): A REDRAW NEVER UN-TOGGLES, WHATEVER ITS
          // SHAPE. A fold the reader opened survives a full page replace
          // exactly as it survives a single-card upsert, so the expansions are
          // snapshotted by row id here, across the teardown.
          carriedFolds = snapshotExpanded(
            [...states].flatMap(([id, state]) =>
              state.body === null
                ? []
                : [[id, state.body] as [string, HTMLElement]],
            ),
          );
          keptOpen = openMergeBubbles();
          clearRows();
        }
        for (let i = 0; i < incoming.length; i += 1)
          adoptPageRow(incoming[i], keys[i]);
        if (placement === "replace") reopenMergeBubbles(keptOpen);
        logPagePlaced(placement, keys);
        pageArrived = true;
        // A ROW THE REPLACE DID NOT SERVE AGAIN IS GONE: its keys drop rather
        // than linger for a row that will never be drawn.
        if (placement === "replace")
          retainRows(carriedFolds, new Set(states.keys()));
        announce();
        if (placement === "replace") placeAfterReplace();
        else keepPlaceAbovePrepend(above);
        return;
      }
      case "error":
        drawPageError(result.value);
        announce();
        return;
      default:
        unreachableArm("FeedPage.result", armName(result));
    }
  }

  /** Take a page's EDGE as the walk's: whether "load previous page" is offered. */
  function applyEdge(success: FeedPageSuccess): void {
    const edge = requireCase(success.edge, "FeedPageSuccess.edge");
    if (edge.case === "hasMore") opts.host.prepend(loadMore);
    else loadMore.remove();
    walkEdge = edge.case;
  }

  /**
   * The order of the oldest row this feed holds, exactly as the daemon served
   * it: what an older page is asked for above. Undefined while it holds none.
   */
  function oldestHeld(): FeedRowOrder | undefined {
    const id = order[0];
    if (id === undefined) return undefined;
    return requireMessage(heldState(id).row.order, "FeedRow.order");
  }

  /** The rows whose MERGE bubble the reader left open on this page, by row id. */
  function openMergeBubbles(): string[] {
    return [...states].flatMap(([id, state]) =>
      state.bubble !== null &&
      state.bubble.isHeldOpenByReader() &&
      isMergeBubble(state.bubble.element)
        ? [id]
        : [],
    );
  }

  /**
   * A REPLACE KEEPS THE READER'S OPEN MERGE BUBBLE OPEN (owner ruling,
   * 2026-10-08: the reader's fold always wins). The replace rebuilt every
   * bubble at the daemon's fold, which already carries every fold the daemon
   * recorded; a merge bubble the READER left open on this page and that is
   * served again is opened once more, in case its record has not landed. A
   * bubble open only by the daemon's default takes the replaced row's fold,
   * so a merge that succeeded meanwhile is drawn folded.
   */
  function reopenMergeBubbles(ids: readonly string[]): void {
    for (const id of ids) {
      const bubble = states.get(id)?.bubble ?? null;
      if (bubble === null || bubble.isExpanded()) continue;
      log.info("a page replace rebuilt the open merge bubble {id}; it is opened again", {
        operation: "feed.merge-bubble-kept-open",
        context: { feed: feedName(), row: id },
      }, { id });
      void bubble.expand();
    }
  }

  /**
   * The page could not be completed: drawn WHERE THE ROWS WOULD BE, with the
   * daemon's own sentence and the typed evidence, so a reader is never shown a
   * feed with a silent hole in it.
   */
  function drawPageError(error: FeedPageError): void {
    const headline = requireMessage(error.headline, "FeedPageError.headline");
    const kind = requireCase(error.kind, "FeedPageError.kind");
    const el = document.createElement("div");
    el.className = `feed-page-error ${headlineToneClass(headline.tone)}`;
    el.setAttribute("data-page-error", kind.case);

    const text = document.createElement("div");
    text.className = "feed-page-error-headline";
    text.textContent = headline.text;
    el.append(text);

    switch (kind.case) {
      case "historyReplayTruncated": {
        const evidence = document.createElement("div");
        evidence.className = "feed-page-error-evidence";
        evidence.textContent = kind.value.reason;
        el.append(evidence);
        break;
      }
      default:
        unreachableArm("FeedPageError.kind", armName(kind));
    }
    log.error("a feed page could not be served: {text}", {
      operation: "feed.page-error",
      context: { feed: feedName(), arm: kind.case },
    }, { text: headline.text });
    replaceTicking(errorSlot, [el]);
  }

  /** See FeedController.resume. */
  function resume(): FeedResume | undefined {
    if (!placed) return undefined;
    const held = [...states.values()].flatMap((state) =>
      state.row.revision === undefined || state.row.id === undefined
        ? []
        : [{ id: state.row.id, revision: state.row.revision }],
    );
    return create(FeedResumeSchema, { held });
  }

  /** See FeedController.applyOpened. */
  function applyOpened(page: FeedPage, resumed: OpenFeedResumed | undefined): void {
    if (resumed === undefined) applyPage(page, "replace");
    else applyResumed(page, resumed);
  }

  /** See FeedController.reopen: the step `serializeWalk` runs. */
  async function reopenStep(
    open: (resume: FeedResume | undefined) => Promise<OpenFeedResponse | null>,
  ): Promise<OpenFeedResponse | null> {
    const response = await open(resume());
    if (response === null) return null;
    const result = requireCase(response.result, "OpenFeedResponse.result");
    if (result.case === "success") {
      applyOpened(requireMessage(result.value.page, "OpenFeedSuccess.page"), result.value.resumed);
    }
    return response;
  }

  /**
   * See FeedController.applyResumed.
   *
   * A REATTACH RESUMES, IT NEVER REDRAWS (docs/protobuf-design/feed-resume.md).
   * Each row the answer carries goes through `upsert`, which draws nothing for
   * a row equal to the one held, so even a daemon that sent every row again
   * could not redraw an unchanged one; and the daemon sends only rows whose
   * revision differs. The newest page's span is the oldest key among the rows
   * it names; a held row sorting in it that it does not name has left.
   */
  function applyResumed(page: FeedPage, resumed: OpenFeedResumed): void {
    const result = requireCase(page.result, "FeedPage.result");
    if (result.case === "error") {
      drawPageError(result.value);
      announce();
      return;
    }
    if (result.case !== "success") {
      unreachableArm("FeedPage.result", armName(result));
      return;
    }
    const incoming = result.value.rows;
    const keys = incoming.map(orderKeyOf);
    const standing = new Set(resumed.standing.map((id) => id.value));
    const incomingKey = new Map(incoming.map((row, i) => [requireMessage(row.id, "FeedRow.id").value, keys[i]]));
    let spanStart: string | undefined;
    for (const id of standing) {
      const key = incomingKey.get(id) ?? states.get(id)?.key;
      if (key !== undefined && (spanStart === undefined || key < spanStart)) spanStart = key;
    }
    const left = spanStart === undefined
      ? []
      : [...states].filter(([id, state]) => !standing.has(id) && state.key >= spanStart).map(([id]) => id);
    for (const removed of result.value.removed) remove(removed.value);
    for (const id of left) remove(id);
    for (let i = 0; i < incoming.length; i += 1) {
      const row = incoming[i];
      const id = requireMessage(row.id, "FeedRow.id").value;
      const held = states.get(id);
      // A SUCCESSOR MAY PLACE A ROW AT ANOTHER KEY than the daemon that drew
      // it: the resume re-places it there, where every later push of this
      // daemon will be ordered, rather than recording a broken invariant.
      if (held !== undefined && held.key !== keys[i] && !settlesPinned(held, row, keys[i])) {
        log.info("feed row {id} resumed at another order key; it is placed again there", {
          operation: "feed.resume-row-rekeyed",
          context: { feed: feedName(), row: id, placed_key: held.key, resumed_key: keys[i] },
        }, { id });
        remove(id);
      }
      upsert(row);
    }
    log.info("resumed a {rows}-row page against the rows held", {
      operation: "feed.page-resumed",
      context: { feed: feedName(), standing: standing.size, left: left.length },
    }, { rows: incoming.length });
    if (left.length > 0 || result.value.removed.length > 0) announce();
  }

  /** One live upsert: replace in place if seen, insert at its key if new. */
  function upsert(row: FeedRow): void {
    const id = requireMessage(row.id, "FeedRow.id").value;
    const key = orderKeyOf(row);
    const held = states.get(id);
    // A REMOVAL is the DUAL of an upsert, delivered on the same tail: the
    // daemon retired the row it keys, so drop it live rather than replace it.
    if (row.row.case === "removed") {
      if (held !== undefined) keepKey(held, id, key);
      remove(id);
      announce();
      if (row.row.value.rolledBack !== undefined) parkOnRollback(id);
      return;
    }
    // A RE-PUSH OF THE ROW EXACTLY AS DRAWN CHANGES NOTHING, so it draws
    // nothing. The daemon repaints its opening page on every turn open (up to
    // 200 rows re-pushed unchanged); redrawing each one rebuilt its element and
    // could move the content under a reader (owner rule, 2026-09-23: the user
    // owns the scroll).
    if (held !== undefined && equals(FeedRowSchema, held.row, row)) {
      log.debug("feed row {id} was re-pushed unchanged; nothing is redrawn", {
        operation: "feed.row-unchanged",
        context: { feed: feedName(), row: id },
      }, { id });
      return;
    }
    if (held !== undefined) {
      replaceHeld(held, row, id, key);
      return;
    }
    insertPushed(row, id, key);
  }

  /**
   * A push of a row this feed holds: redrawn IN PLACE, never moved — unless it
   * is a pinned row settling, which moves once to its settled key.
   */
  function replaceHeld(
    held: RowState,
    row: FeedRow,
    id: string,
    key: string,
  ): void {
    log.debug("replacing feed row {id}", {
      operation: "feed.row-replaced",
      context: { feed: feedName(), row: id, kind: row.row.case ?? "unset" },
    }, { id });
    // A DIVIDER ALREADY HELD HAS ALREADY TRUNCATED: a re-push of it (a second
    // delivery, a redraw on a moved opening) truncates nothing, so the rows a
    // reader paged back to above it stay (2026-11-25 11:23:02: a re-pushed
    // compaction divider dropped the 47 rows the walk had just loaded, and the
    // view kept their scroll offset over an empty feed).
    const boundedBefore = separationBoundsFeed(held.row);
    if (settlesPinned(held, row, key)) settle(held, id, key);
    else keepKey(held, id, key);
    updateHeld(held, row);
    if (!boundedBefore) truncateAtSeparation(row, id);
    announce();
  }

  /**
   * A push of a row this feed has never held: placed at ITS KEY, whatever the
   * moment it arrived. A key sorting before every held row while older pages
   * remain is unloaded history and is not drawn; the walk serves it in place.
   */
  function insertPushed(row: FeedRow, id: string, key: string): void {
    const index = positionOf(key, id);
    if (index === 0 && order.length > 0 && walkEdge === "hasMore") {
      log.info(
        "feed row {id} sorts before every loaded row; it is unloaded history, left to the walk",
        {
          operation: "feed.row-placed",
          context: {
            feed: feedName(),
            row: id,
            key,
            outcome: "unloadedHistory",
            oldest: keyAt(0),
          },
        }, { id },
      );
      return;
    }
    const atTail = index === order.length;
    const placed = { feed: feedName(), key, outcome: atTail ? "appended" : "inserted", position: index };
    if (atTail) log.info("feed row {row} appended at the tail", { operation: "feed.row-placed", context: placed }, { row: id });
    else {
      log.info(
        "feed row {row} inserted at position {position_text} of {rows}",
        { operation: "feed.row-placed", context: placed },
        { row: id, position_text: index.toString(), rows: order.length },
      );
    }
    const below = atTail ? null : sampleSuccessor(index);
    insertAt(row, id, key, index, "push");
    truncateAtSeparation(row, id);
    if (separationBoundsFeed(row) && !separationEndsHistory(row)) {
      reanchoring += 1;
      walkFaces.setLoading(true);
      void guardMalformed(
        opts.ctx,
        "feed.walk-reanchor",
        serializeWalk(() => reanchorAtCompaction(id)),
      );
    }
    announce();
    keepPlaceAboveInsert(below);
    if (isSentPrompt(row)) parkOnSentPrompt(id);
  }

  /**
   * A page's row: a held one is redrawn in place (its key kept), a new one is
   * inserted at its key. A page is never unloaded history — it IS the walk.
   */
  function adoptPageRow(row: FeedRow, key: string): void {
    const id = requireMessage(row.id, "FeedRow.id").value;
    const held = states.get(id);
    if (held !== undefined) {
      if (settlesPinned(held, row, key)) settle(held, id, key);
      else keepKey(held, id, key);
      updateHeld(held, row);
      return;
    }
    const index = positionOf(key, id);
    log.debug("page row {id} placed at position {index}", {
      operation: "feed.page-row-placed",
      context: { feed: feedName(), row: id, key, position: index },
    }, { id, index });
    insertAt(row, id, key, index, "page");
  }

  /** One INFO record per page placed: how many rows, and the keys they span. */
  function logPagePlaced(
    placement: "replace" | "prepend",
    keys: readonly string[],
  ): void {
    log.info(
      "placed a {placement} page of {length} rows by their keys",
      {
        operation: "feed.page-placed",
        context: {
          feed: feedName(),
          
          rows: keys.length,
          first_key: keys[0] ?? "none",
          last_key: keys[keys.length - 1] ?? "none",
          held: order.length,
        },
      }, { placement, length: keys.length },
    );
    if (placement === "replace") logPagePainted(keys.length);
  }

  /**
   * THE FRAME THAT SHOWS A REPLACED PAGE: the second animation frame after the
   * placement, which runs once the first frame carrying the rows has painted
   * (the same measure as `page.shown-frame`). A page loaded for a switch has no
   * shown edge to end on, so this is where its switch ends, as the user sees it.
   */
  function logPagePainted(rows: number): void {
    const placedAt = performance.now();
    nextFrame(() => {
      nextFrame(() => {
        log.info("the replaced page's rows painted", {
          operation: "feed.page-painted",
          context: { feed: feedName(), rows, ms: Math.round((performance.now() - placedAt) * 10) / 10 },
        });
      });
    });
  }

  /**
   * THE ONE MOVE A ROW MAKES (FeedRowOrder.pinned): a held row drawn PINNED to
   * the feed's bottom, pushed with another key and no longer pinned, has
   * SETTLED. Every other key change is `keepKey`'s violation.
   */
  function settlesPinned(held: RowState, row: FeedRow, key: string): boolean {
    return (
      held.key !== key &&
      held.row.order?.pinned !== undefined &&
      row.order?.pinned === undefined
    );
  }

  /**
   * Re-file a settling row at its settled key. The daemon mints that key just
   * after the feed's newest placed row, so the row stays where the reader saw
   * it and every row placed afterward lands below it.
   */
  function settle(held: RowState, id: string, key: string): void {
    const from = order.indexOf(id);
    if (from >= 0) order.splice(from, 1);
    const index = positionOf(key, id);
    fileAt(id, index);
    log.info("feed row {id} settled from the feed's bottom at its key", {
      operation: "feed.row-settled",
      context: {
        feed: feedName(),
        row: id,
        pinned_key: held.key,
        key,
        position: index,
      },
    }, { id });
    held.key = key;
  }

  /**
   * THE KEY IS FIXED ONCE PLACED (FeedRowOrder). A push of a held row
   * carrying another key is the daemon's invariant violation: recorded at
   * ERROR with both keys, and the row stays exactly where its first key put it.
   */
  function keepKey(held: RowState, id: string, key: string): void {
    if (held.key === key) return;
    log.error(
      "feed row {id} was re-pushed with a different order key; it stays where it was placed",
      {
        operation: "feed.row-order-changed",
        context: {
          feed: feedName(),
          row: id,
          placed_key: held.key,
          pushed_key: key,
        },
      }, { id },
    );
  }

  /**
   * Where KEY belongs among the held rows: the index of the first row whose key
   * sorts AFTER it, found by binary search. Keys compare as strings, code unit
   * by code unit, and are never parsed (FeedRowOrder). A key already held by
   * another row is the daemon's invariant violation, recorded at ERROR; the row
   * still lands just after its twin.
   */
  function positionOf(key: string, id: string): number {
    let lo = 0;
    let hi = order.length;
    while (lo < hi) {
      const mid = (lo + hi) >>> 1;
      if (keyAt(mid) <= key) lo = mid + 1;
      else hi = mid;
    }
    if (lo > 0 && keyAt(lo - 1) === key) {
      log.error(
        "feed row {id} carries an order key another row of this feed already holds",
        {
          operation: "feed.row-order-duplicate",
          context: { feed: feedName(), row: id, key, holder: order[lo - 1] },
        }, { id },
      );
    }
    return lo;
  }

  /** The key of the row held at INDEX. */
  function keyAt(index: number): string {
    return heldState(order[index]).key;
  }

  /**
   * Sample the row a new row is inserted just above (the one now at INDEX), its
   * top and the scroll box's top, BEFORE the insert. Null without a scroll box
   * (a sub-feed; the same standing a prepend has there).
   */
  function sampleSuccessor(index: number): InsertSample | null {
    if (opts.scroll === undefined) return null;
    const id = order[index];
    const state = heldState(id);
    return {
      id,
      element: state.element,
      boxTop: opts.scroll.box.getBoundingClientRect().top,
      top: state.element.getBoundingClientRect().top,
    };
  }

  /**
   * KEEP THE READER'S CONTENT IN PLACE WHEN A LATE ROW LANDS ABOVE THEM.
   *
   * A row inserted at its key goes just above the row sampled before the
   * insert. When that row started ABOVE the viewport, so does the new one, and
   * everything the reader sees moved down by exactly how far the sampled row
   * moved: the view shifts by that, through the tail owner
   * (`prependCompensation`, the same pass a prepend uses — no new writer). A
   * row landing in view or below it moves nothing; a following reader is kept
   * at the tail by `announce`. The sampled row DETACHED is an invariant
   * violation (an insert only adds a row), recorded as one.
   */
  function keepPlaceAboveInsert(below: InsertSample | null): void {
    if (opts.scroll === undefined || below === null) return;
    if (!below.element.isConnected) {
      log.error(
        "an insert detached the row the reader's place was measured from",
        {
          operation: "feed.insert-anchor-detached",
          context: { feed: feedName(), row: below.id },
        },
      );
      return;
    }
    if (below.top >= below.boxTop) {
      log.debug("a late row landed in or below the viewport; the view stays", {
        operation: "feed.insert-in-view",
        context: {
          feed: feedName(),
          row: below.id,
          top: below.top,
          box_top: below.boxTop,
        },
      });
      return;
    }
    const grown = below.element.getBoundingClientRect().top - below.top;
    log.debug(
      "a late row grew {grown}px above the reader; the view shifts by it",
      {
        operation: "feed.insert-kept-place",
        context: { feed: feedName(), row: below.id },
      }, { grown },
    );
    opts.scroll.tail.prependCompensation(grown);
  }

  /**
   * THE FEED LANDS AT ITS TAIL AFTER A REPLACE.
   *
   * A feed's FIRST page is its initial placement (`initialPlacement`); a later
   * replace -- a re-open after reconnect, stream recovery or daemon handover --
   * lands at the tail too (`replaceRestore`, owner ruling 2026-09-23).
   * Regression (fix/feed-scroll-anchor-and-prompt-park): a replace used to
   * restore an anchor by an attribute no row carries, leaving the reader at the
   * TOP. Root feed only: a sub-feed has no scroll box of its own.
   */
  function placeAfterReplace(): void {
    const first = !placed;
    placed = true;
    if (opts.scroll === undefined) return;
    log.debug(
      "a {page} page landed the feed at its tail",
      {
        operation: "feed.replace-parked",
        context: { feed: feedName(), rows: order.length, first },
      }, { page: first ? "first" : "replaced" },
    );
    if (first) opts.scroll.tail.initialPlacement();
    else opts.scroll.tail.replaceRestore();
  }

  /**
   * A ROLLBACK PUTS THE READER AT THE TAIL (owner request, 2026-10-20).
   *
   * Called after a removal the daemon marked as a rollback's
   * (`frontend.v1.FeedRowRemoved.rolled_back`) has been applied, so the feed
   * lands where the conversation now ends, whatever the reader was looking at
   * (the rollback's own prompt picker centers the prompt it picks). One
   * rollback removes several rows; each parks, and a park at the tail already
   * standing moves nothing. Root feed only, like every other move of the
   * scroll box.
   */
  function parkOnRollback(id: string): void {
    if (opts.scroll === undefined) return;
    log.debug("a rolled-back row {id} was removed; the feed parks at its tail", {
      operation: "feed.rollback-parked",
      context: { feed: feedName(), row: id },
    }, { id });
    opts.scroll.tail.rolledBack();
  }

  /**
   * A PROMPT JUST SENT PUTS THE READER AT THE TAIL (owner ruling, 2026-09-23).
   *
   * Called only after the prompt's bubble has been painted, and only on its
   * FIRST LIVE placement (see `isSentPrompt`), so a redraw of a held prompt, a
   * replace and a history prepend never re-park. It parks at the feed's TAIL
   * rather than on the prompt: whatever was drawn after the prompt is where
   * the feed lands, and `park` latches the follow so the turn's output keeps
   * autoscrolling. Root feed only, like every other move of the scroll box.
   *
   * Once parked, the prompt's bubble GLIDES up into place from behind the
   * footer (send-glide.ts): this is the one seam that knows a prompt was just
   * sent, so a prompt drawn from history never glides.
   */
  function parkOnSentPrompt(id: string): void {
    if (opts.scroll === undefined) return;
    log.debug("a newly sent prompt {id} parked the feed at its tail", {
      operation: "feed.sent-prompt-parked",
      context: { feed: feedName(), row: id },
    }, { id });
    opts.scroll.tail.promptSent();
    const state = states.get(id);
    // A placed row is always drawn (`drawBody`), so a sent prompt with no body
    // is this view's own bug, not the wire's.
    if (state?.body == null) throw new Error(`sent prompt ${id} was parked on before its row was drawn`);
    glideSentPrompt(state.element, state.body);
  }

  /**
   * Sample the first row already drawn and where its top sits, BEFORE a prepend
   * lands rows above it. Null when the feed draws no row yet.
   */
  function sampleFirstRow(): {
    id: string;
    element: HTMLElement;
    top: number;
  } | null {
    const id = order[0];
    if (id === undefined) return null;
    const state = states.get(id);
    if (state === undefined) return null;
    return {
      id,
      element: state.element,
      top: state.element.getBoundingClientRect().top,
    };
  }

  /**
   * KEEP THE READER'S CONTENT IN PLACE WHEN OLDER ROWS LAND ABOVE IT.
   *
   * Everything a prepend adds sits above every row the reader could be looking
   * at, so the height that grew above the viewport is exactly how far the row
   * that USED to be first moved down; the view shifts by that, through the tail
   * owner (`prependCompensation`). A reader who is following has already been
   * kept at the tail by `announce`, so the growth is not applied on top of it.
   *
   * A first row the prepend DETACHED is an invariant violation (a prepend only
   * ever adds rows above), and is recorded as one rather than guessed around.
   */
  function keepPlaceAbovePrepend(
    above: { id: string; element: HTMLElement; top: number } | null,
  ): void {
    if (opts.scroll === undefined || above === null) return;
    if (!above.element.isConnected) {
      log.error(
        "a prepend detached the row the reader's place was measured from",
        {
          operation: "feed.prepend-anchor-detached",
          context: { feed: feedName(), row: above.id },
        },
      );
      return;
    }
    const grown = above.element.getBoundingClientRect().top - above.top;
    log.debug(
      "a prepend grew {grown}px above the reader; the view shifts by it",
      {
        operation: "feed.prepend-kept-place",
        context: { feed: feedName(), row: above.id },
      }, { grown },
    );
    opts.scroll.tail.prependCompensation(grown);
  }

  /**
   * Apply the daemon's feed selection (`FeedSelection`, one oneof).
   *
   * THREE EFFECTS, in the order the reader experiences them:
   *  - the selection mark (a bubble's grey fill) moves to the selected row (a final response or a
   *    prompt) and off every other row's -- a re-push (M-s-j/M-s-k)
   *    marks one row and clears the rest, and `none` clears them all;
   *  - while a row is selected the follow is released, so new rows append
   *    without pulling the viewport off the selection. When the selection
   *    ends the feed either stays where the reader has it (`return_to_tail`:
   *    the reader dismissed it, and `stay`: the row left the viewport, both
   *    `selectionEnded`, owner ruling 2026-11-20 superseding the dismissal's
   *    return to the tail), or holds still
   *    under the bubble the reader clicked to deselect (`hold`,
   *    `selectionClicked`);
   *  - a newly selected row moves the viewport as its arm's `viewport` says:
   *    a selection STEPPED from Emacs (`center`) is scrolled to the middle of
   *    the viewport, clamped at the feed edges (`selectionMoved`).
   *
   * THE READER'S CLICK NEVER MOVES THE FEED (owner request, 2026-10-15). A
   * selection the reader made or ended by CLICKING a bubble (`hold`) centers
   * nothing: the clicked bubble holds still where the reader sees it while it
   * expands, and while the bubble selected before it collapses
   * (`selectionClicked`). The hold is taken BEFORE either changes height, so
   * the anchoring measures the change against the clicked row. This is
   * specific to the click: a step from Emacs still centers.
   *
   * ONLY A CHANGE MOVES THE FEED (owner rule, 2026-09-23: the user owns the
   * scroll). A push that restates the state already applied -- `none` re-sent
   * on a re-open, the same row pushed again -- moves nothing.
   */
  function applySelection(selection: FeedSelection): void {
    // THE NODE A PROMPT'S ENTRY REVEALS stands boxed while its selection does
    // (revealed-node.ts).
    applyRevealedNode(document, selection);
    const arm = requireCase(selection.selection, "FeedSelection.selection");
    const was = selectedRow;
    switch (arm.case) {
      case "none": {
        const viewport = requireCase(
          arm.value.viewport,
          "FeedSelectionNone.viewport",
        );
        if (was === null) {
          markSelectedRow(null);
          expandSelected(null);
          log.debug("an empty selection was restated; the feed stays", {
            operation: "feed.selection-unchanged",
            context: { feed: feedName(), selected: "none" },
          });
          return;
        }
        if (viewport.case === "hold") {
          opts.scroll?.tail.selectionClicked(
            states.get(was)?.element ?? null,
            false,
          );
        }
        markSelectedRow(null);
        selectedRow = null;
        expandSelected(null);
        switch (viewport.case) {
          case "returnToTail":
          case "stay":
            opts.scroll?.tail.selectionEnded();
            return;
          case "hold":
            return;
          default: {
            const other: { case: string } = viewport;
            return unreachableArm("FeedSelectionNone.viewport", other.case);
          }
        }
      }
      case "response":
      case "prompt":
      case "bubble": {
        const message = SELECTION_ARM_MESSAGE[arm.case];
        const row = requireMessage(arm.value.row, `${message}.row`);
        const viewport = requireCase(
          requireMessage(arm.value.viewport, `${message}.viewport`).viewport,
          "FeedSelectionRowViewport.viewport",
        );
        const changed = was !== row.value;
        if (changed && viewport.case === "hold") {
          opts.scroll?.tail.selectionClicked(findRowElement(row), true);
        }
        markSelectedRow({ kind: arm.case, row });
        selectedRow = row.value;
        expandSelected(row.value);
        if (!changed) {
          log.debug("the selection restated its row; the feed stays", {
            operation: "feed.selection-unchanged",
            context: { feed: feedName(), selected: arm.case, row: row.value },
          });
          // A LINKED LABEL CLICKED AGAIN flashes its entry again, though the
          // prompt it reveals is already the selection.
          if (viewport.case === "reveal") revealEntry(row, viewport.value.entryLabel);
          return;
        }
        switch (viewport.case) {
          case "center":
            centerOnRow(row);
            return;
          case "reveal":
            centerOnEntry(row, viewport.value.entryLabel);
            revealEntry(row, viewport.value.entryLabel);
            return;
          case "revealNode":
            centerOnNode(row, viewport.value.label);
            return;
          case "hold":
            return;
          default: {
            const other: { case: string } = viewport;
            return unreachableArm("FeedSelectionRowViewport.viewport", other.case);
          }
        }
      }
      default: {
        const other: { case: string } = arm;
        return unreachableArm("FeedSelection.selection", other.case);
      }
    }
  }

  /**
   * SELECTED AND EXPANDED ARE ONE STATE (owner ruling, 2026-10-01): open the
   * selected governed bubble's box and close every other governed bubble's, so
   * at most one is ever expanded. A bubble drawn uncapped has no box to open.
   * Every open and close goes through the one expand and the one collapse.
   */
  function expandSelected(selected: string | null): void {
    for (const state of states.values()) {
      if (!state.element.hasAttribute(SELECTION_GOVERNED_ATTRIBUTE)) continue;
      const box = state.element.querySelector<HTMLElement>(
        `.${BUBBLE_CLASS} > .${BUBBLE_SCROLL_CLASS}`,
      );
      if (box === null) continue;
      const open = feedRowId(state.element) === selected;
      if (open === isExpanded(box)) continue;
      if (open) expandSection(box, opts.onSelectionExpand);
      else collapseSection(box, opts.onSelectionExpand);
    }
  }

  /**
   * Put the selection mark (`SELECTED_ROW_ATTRIBUTE`, valued with the row's
   * kind) on the named row and strip it from every other row of this feed, and
   * point the left-view watch at it. Null clears the mark everywhere. A named
   * row this feed has not drawn (a page not walked back to) is reported and
   * nothing is marked — the same tolerance `markFinalAnswer` has, since
   * guessing which row to mark is worse than none.
   */
  function markSelectedRow(
    selected: { kind: SelectedArm; row: FeedId } | null,
  ): void {
    const target = selected === null ? null : findRowElement(selected.row);
    if (selected !== null && target === null) {
      log.debug("the selection names a row this feed has not drawn", {
        operation: "feed.selection-row-absent",
        context: { feed: feedName(), row: selected.row.value },
      });
    }
    for (const state of states.values()) {
      if (selected !== null && state.element === target) {
        state.element.setAttribute(SELECTED_ROW_ATTRIBUTE, selected.kind);
      } else {
        state.element.removeAttribute(SELECTED_ROW_ATTRIBUTE);
      }
      // The mark goes on the row's CARD: a final response's border turns from
      // green to the selection color there, and a prompt's border takes it.
      syncSelectedEntry(state.element);
    }
    opts.selectionVisibility?.watch(
      selected === null || target === null
        ? null
        : { element: target, id: selected.row },
    );
  }

  /** Flash ROW's entry answering LABEL, which a linked label revealed (entries.ts). */
  function revealEntry(row: FeedId, label: string): void {
    const node = findRowElement(row);
    if (node === null) {
      log.debug("the selection reveals an entry of a row this feed has not drawn", {
        operation: "feed.selection-reveal-absent",
        context: { feed: feedName(), row: row.value, label },
      });
      return;
    }
    flashEntryOncePainted(node, label);
  }

  /**
   * THE SELECTION'S JUMPS CENTER THE THING THEY NAME (owner rule, 2026-11-20),
   * each through the one centering jump (`TailFollow.selectionMoved` with a
   * `centerTarget`): the selected row's own box; a prompt's entry a linked
   * label revealed, its own lines; a response's node, its subtree's lines, never
   * the bubble around them. Each target is read again on every pass the jump
   * holds, so an entry that paints after its prompt expanded, or a tree that
   * re-wraps to the width its expansion gave it, is centered as it finally
   * lies. A thing not yet laid out stands in its row until it is.
   */
  function centerOn(
    row: FeedId,
    named: (node: HTMLElement) => VerticalSpan | null,
    what: { kind: "node" | "entry"; label: string } | null,
  ): void {
    if (opts.scroll === undefined) return;
    const node = findRowElement(row);
    if (node === null) {
      log.debug("the selection centers a row this feed has not drawn", {
        operation: "feed.selection-center-absent",
        context: { feed: feedName(), row: row.value },
      });
      opts.scroll.tail.selectionMoved(null);
      return;
    }
    if (what !== null && named(node) === null) {
      log.debug("the thing the selection names is not laid out yet; its row stands in until it is", {
        operation: "feed.selection-node-absent",
        context: { feed: feedName(), row: row.value, label: what.label, what: what.kind },
      });
    }
    opts.scroll.tail.selectionMoved(centerTarget(opts.scroll.box, () => named(node) ?? elementsSpan([node])));
  }

  /** Center the selected ROW's own box. */
  function centerOnRow(row: FeedId): void {
    centerOn(row, () => null, null);
  }

  /** Center the lines of ROW's entry answering LABEL, which a linked label revealed. */
  function centerOnEntry(row: FeedId, label: string): void {
    centerOn(row, (node) => elementsSpan(entryLines(node, label)), { kind: "entry", label });
  }

  /**
   * Center the subtree of ROW's node LABEL, the node a prompt's entry
   * revealed, centered first inside any capped bubble it is drawn in
   * (node-reveal.ts).
   */
  function centerOnNode(row: FeedId, label: string): void {
    centerOn(row, (node) =>
      revealInBubbles(
        queryAll<HTMLElement>(node, `.${TREE_CLASS}`).flatMap((tree) => subtreeSpan(tree, label)?.lines ?? []),
        `the node ${label}`,
        "center",
      ),
      { kind: "node", label },
    );
  }

  /**
   * Drop one row on a live removal: dispose its bubble, stop its clocks,
   * detach its element, and forget it — the same teardown a row dropped above
   * a separation gets, so nothing keeps ticking or leaks after the daemon
   * retired the row. A removal for a row this feed never held is a no-op.
   */
  function remove(id: string): void {
    const at = order.indexOf(id);
    if (at < 0) {
      log.debug("a removal named a row this feed does not hold: {id}", {
        operation: "feed.row-removed-absent",
        context: { feed: feedName(), row: id },
      }, { id });
      return;
    }
    const state = states.get(id);
    if (state !== undefined) {
      discardRow(state);
      states.delete(id);
    }
    order.splice(at, 1);
    log.info("removed feed row {id}", {
      operation: "feed.row-removed",
      context: { feed: feedName(), row: id },
    }, { id });
  }

  /**
   * THE FEED BEGINS AT THE NEWEST SEPARATION, on this side too.
   *
   * A compaction or a clear arriving on the tail says the rows above it are no
   * longer the conversation, so they leave the screen: after a second
   * compaction the reader would otherwise be looking at two dividers and a
   * superseded summary. Above a compaction they stay reachable through
   * "load previous page" (`reanchorAtCompaction`); above a clear nothing is.
   *
   * The divider itself STAYS, and for a compaction so does the summary it
   * carries: that summary is the whole of what survived, and it lives on this
   * row rather than above it.
   */
  function truncateAtSeparation(row: FeedRow, id: string): void {
    if (!separationBoundsFeed(row)) return;
    // A CLEAR ENDS THE FEED'S HISTORY: the daemon serves nothing above it, so
    // the walk stands at the start and "load previous page" goes, whether or
    // not any row was held above the divider.
    if (separationEndsHistory(row) && walkEdge === "hasMore") {
      walkEdge = "atStart";
      loadMore.remove();
      log.info("a clear put the feed at its start; older pages are no longer offered", {
        operation: "feed.walk-ended-at-clear",
        context: { feed: feedName(), row: id },
      });
    }
    const at = order.indexOf(id);
    if (at <= 0) return;
    const dropped = dropRowsBefore(at);
    log.info(
      "dropped {dropped} rows above the newest separation",
      {
        operation: "feed.truncated-at-separation",
        context: { feed: feedName(), row: id },
      }, { dropped },
    );
  }

  /**
   * Drop the AT oldest rows, each torn down as a retired row is, and answer
   * how many went. The one way rows leave the top of the feed: above a
   * separation, and above the newest daemon page of a page no one sees.
   */
  function dropRowsBefore(at: number): number {
    const dropped = order.splice(0, at);
    for (const gone of dropped) {
      discardRow(heldState(gone));
      states.delete(gone);
    }
    return dropped.length;
  }

  /**
   * FREE THE ROWS OLDER THAN THE NEWEST DAEMON PAGE (owner ruling,
   * 2026-10-15). A page the host stopped showing keeps its newest daemon page
   * and everything pushed after it, and frees the rest; its stream stays open,
   * so a switch back finds every update already drawn, at the tail where a
   * switch lands.
   *
   * THE CUT IS A KEY, NOT A MOMENT. The daemon's newest page is asked for
   * (`first`) only to learn its oldest row's key; rows sorting before that key
   * go, and every row at or after it stays. A row pushed while the ask is in
   * flight, or after, sorts after the cut, so no timing frees a new row.
   *
   * SEARCHING FREED HISTORY is a future feature that must keep this paging
   * scheme: for example the daemon answering a search request with the pages
   * it needs, so the page loads exactly those, rather than a page keeping its
   * whole history loaded to be searchable.
   */
  async function freeBelowNewestPage(): Promise<void> {
    const answer = await askFeedPage({ case: "first" }, (arm, text) => {
      // A PLANNED REFUSAL is the page's deploy handover, not a fault: the
      // trim waits for the next time the host hides the page.
      if (arm === "planned") {
        log.info("a hidden page's trim met the page's handover; it keeps every row until the next time the host hides it", {
          operation: "feed.unshown-trim-deferred",
          context: { feed: feedName(), arm, cause: text },
        });
        return;
      }
      log.warn("a hidden page could not learn its newest daemon page; it keeps every row", {
        operation: "feed.unshown-trim-refused",
        context: { feed: feedName(), arm, cause: text },
      });
    });
    if (answer === null) return;
    const page = requireCase(answer.result, "FeedPage.result");
    switch (page.case) {
      case "success":
        break;
      case "error":
        log.warn("a hidden page's newest daemon page came back as a page error; it keeps every row", {
          operation: "feed.unshown-trim-page-error",
          context: { feed: feedName(), headline: page.value.headline?.text ?? "" },
        });
        return;
      default:
        unreachableArm("FeedPage.result", armName(page));
    }
    const oldest = page.value.rows[0];
    if (oldest === undefined) {
      log.debug("a hidden page's newest daemon page holds no row; nothing is freed", {
        operation: "feed.unshown-trim-empty",
        context: { feed: feedName() },
      });
      return;
    }
    const cut = orderKeyOf(oldest);
    const at = order.findIndex((id) => heldState(id).key >= cut);
    const dropped = dropRowsBefore(at < 0 ? order.length : at);
    if (dropped > 0) applyEdge(page.value);
    log.info("a hidden page freed {dropped} rows older than its newest daemon page", {
      operation: "feed.unshown-trim",
      context: { feed: feedName(), cut, kept: order.length },
    }, { dropped });
    if (dropped === 0) return;
    announce();
    parkOnFreed(dropped);
  }

  /**
   * THE FREED ROWS WERE ABOVE THE VIEW, so the view parks at the tail, where
   * a switch back lands anyway: a click hold the reader left on the page
   * would otherwise keep its floor, and the view, below the rows that remain
   * (`TailFollow.olderRowsFreed`). Root feed only, like every other move of
   * the scroll box.
   */
  function parkOnFreed(dropped: number): void {
    if (opts.scroll === undefined) return;
    log.debug("a hidden page freed {dropped} older rows; the feed parks at its tail", {
      operation: "feed.unshown-trim-parked",
      context: { feed: feedName() },
    }, { dropped });
    opts.scroll.tail.olderRowsFreed();
  }

  /** The state of held row ID; a row in the order is always held. */
  function heldState(id: string): RowState {
    const state = states.get(id);
    if (state === undefined) {
      throw new Error(`feed: row ${id} is ordered but not held`);
    }
    return state;
  }

  /**
   * Redraw a HELD row from its re-push. It keeps its element and its place and
   * is only marked dirty — that is what makes an upsert a REPLACEMENT of the
   * drawing rather than a rebuild of the row, and what lets an open bubble
   * survive a re-push of its own head.
   */
  function updateHeld(held: RowState, row: FeedRow): void {
    if (adoptInPlace(held, row)) {
      recordHover(held.element, row);
      return;
    }
    held.row = row;
    held.dirty = true;
    applyRowAttributes(held.element, row);
    recordHover(held.element, row);
  }

  /**
   * Put a NEW row in the store at INDEX, the position its KEY was found at
   * (`positionOf`). This is the one place a row enters the order.
   */
  function insertAt(
    row: FeedRow,
    id: string,
    key: string,
    index: number,
    arrival: RowArrival,
  ): void {
    const element = document.createElement("article");
    element.className = "feed-item";
    applyRowAttributes(element, row);
    recordHover(element, row);
    const state: RowState = {
      row,
      key,
      element,
      body: null,
      bubble: null,
      dirty: true,
      arrival,
    };
    states.set(id, state);
    fileAt(id, index);
    if (!isBubbleRow(row)) return;
    // A bubble owns its own element for its whole life: the head redraws inside
    // it and the sub-feed hangs beneath it, so the row's body is never replaced.
    const bubble = opts.bubble(row, rowContextFor(row, arrival));
    state.bubble = bubble;
    state.body = bubble.element;
    state.dirty = false;
    carryForRow(id, bubble.element);
    element.append(bubble.element);
    mirrorState(state);
  }

  /**
   * THE ONE INSERTION INTO THE ORDER: ID at INDEX, the position its key's
   * binary search found (`positionOf`), never an arrival position.
   */
  function fileAt(id: string, index: number): void {
    order.splice(index, 0, id);
  }

  /** Drop every row: the feed is being repainted from a fresh newest page. */
  function clearRows(): void {
    for (const state of states.values()) discardRow(state);
    states.clear();
    order.length = 0;
  }

  // ---- drawing ----------------------------------------------------------

  /**
   * The element for ROW, built once and updated only when the row changed.
   *
   * Reuse is what preserves everything the reader did inside a row — an open
   * fold, an expanded output, a bubble's own sub-feed — across pushes that
   * touched some OTHER row.
   */
  function drawRow(row: FeedRow): HTMLElement {
    const id = requireMessage(row.id, "FeedRow.id").value;
    const state = states.get(id);
    if (state === undefined)
      throw new Error(`feed: asked to draw unheld row ${id}`);
    if (!state.dirty) return state.element;
    state.dirty = false;
    drawBody(state);
    return state.element;
  }

  /**
   * Re-open the folds the reader had open on this row before a page replace.
   *
   * Spent once: the snapshot describes the page that was torn down, and a row's
   * later redraws carry their own state forward through `carryExpanded`.
   */
  function carryForRow(rowId: string, body: HTMLElement): void {
    const keys = carriedFolds.get(rowId);
    if (keys === undefined) return;
    carriedFolds.delete(rowId);
    applyExpanded(cappedSectionsOf(body), keys);
  }

  /** Draw (or redraw) one row's body inside its chrome. */
  function drawBody(state: RowState): void {
    const previous = state.body ?? undefined;
    if (state.bubble !== null) {
      // A bubble redraws its own head and keeps its sub-feed; replacing the
      // element here would tear down an open bubble on every push.
      state.bubble.update(state.row);
      mirrorState(state);
      return;
    }
    let body: HTMLElement;
    try {
      body = drawRowBody(state.row, rowContextFor(state.row, state.arrival, previous));
    } catch (err) {
      if (!isMalformedView(err)) throw err;
      body = malformedPlaceholder(err, state.row);
    }
    if (previous === undefined) {
      carryForRow(requireMessage(state.row.id, "FeedRow.id").value, body);
    }
    if (body === previous) {
      // THE RENDERER UPDATED ITS OWN ELEMENT IN PLACE (the response bubble
      // does): nothing is replaced, so the reader's folds, the scroll position
      // inside the bubble and the content under it all stay where they are.
      mirrorState(state);
      return;
    }
    if (previous !== undefined) {
      // R2: THE WIRE'S FOLD IS THE INITIAL FOLD. A push says how a section
      // STARTS; after that the reader's own toggle wins, so a re-push of the
      // same row may never re-collapse what they opened. The NAMED folds read
      // their state back off `rc.previous` themselves; the CAPPED sections
      // (`.tool-fold` and its siblings — a whole skill or tool-call card is
      // one) are keyed by class, and this is the one seam that carries them.
      carryExpanded(previous, body);
      // A CARD THE READER IS SCROLLED INSIDE IS MORPHED, NOT REPLACED
      // (keep-scroll.ts): the box they scrolled never leaves the document, so
      // a push cannot throw them back to its top. It runs after the fold
      // carry, so the morph brings `.expanded` along.
      if (keepScrolled(previous, body)) {
        mirrorState(state);
        return;
      }
      stopTicking(previous);
      previous.remove();
    }
    state.body = body;
    state.element.prepend(body);
    mirrorState(state);
    // THE GREEN FINAL-ANSWER TREATMENT IS NO LONGER RE-ASSERTED HERE. It is a
    // DATA property the daemon stamps on the answering response row
    // (`FeedResponse.final_answer`), which cards/response.ts draws from on every
    // (re)draw — so a rebuilt bubble carries the green from its own data and
    // needs no per-redraw re-assertion from the chrome.
  }

  /**
   * THE CARD'S STATE, REPEATED ON THE ROW CHROME.
   *
   * A card carries `data-state` with its own state/outcome arm (preamble §5).
   * The chrome is what a reader — and every query that starts from a row —
   * holds, so the arm is mirrored up onto the `<article>`: one row, one place
   * to ask what state it is in. It is COPIED, never derived: the row chrome
   * knows nothing about which arms exist and states only what the card stated.
   */
  function mirrorState(state: RowState): void {
    mirror(state, "data-state");
    // A bubble says whether it is open on itself; the row is what a reader —
    // and the reveal walk — holds, so it says the same thing.
    mirror(state, "data-expanded");
    // THE SELECTION MARK IS THE ROW'S FACT, DRAWN ON ITS CARD: a card a push
    // replaced inherits it from the row it is drawn in (selected-entry.ts).
    syncSelectedEntry(state.element);
  }

  /** Copy one attribute from the row's body up onto its chrome. */
  function mirror(state: RowState, attribute: string): void {
    const drawn = state.body?.getAttribute(attribute) ?? null;
    if (drawn === null) {
      state.element.removeAttribute(attribute);
      return;
    }
    state.element.setAttribute(attribute, drawn);
  }

  /**
   * The body of one row, by arm.
   *
   * The four kinds the feed core draws itself are here; every other arm is an
   * injected renderer's, and the bubble arms never reach this function at all
   * (they are recognized when the chrome is built).
   */
  function drawRowBody(row: FeedRow, rc: RowContext): HTMLElement {
    const arm = requireCase(row.row, "FeedRow.row");
    switch (arm.case) {
      case "userPrompt": {
        const body = drawFeedUserPrompt(arm.value, requireRowId(rc), rc.previous);
        // A SUBMITTED PROMPT'S ECHO ENDS AT ITS ROW'S FIRST DRAW (prompt-echo.ts).
        userPromptDrawn(row.turn?.value);
        return body;
      }
      case "agentPrompt":
        return drawFeedAgentPrompt(arm.value, requireRowId(rc), rc.previous);
      case "peerMessage":
        return drawPeerMessageWithQuestion(arm.value, rc);
      case "subagentHandback":
        return drawFeedSubagentHandback(arm.value);
      case "mergeHandback":
        return drawFeedMergeHandback(arm.value);
      case "turnEnded":
        return drawFeedTurnEnded(arm.value, rc);
      case "separation":
        return drawFeedSessionSeparation(arm.value, rc);
      case "activity":
        return drawActivity(arm.value, rc);
      case "detachedShell":
        return opts.renderers.shell(
          requireMessage(arm.value.shell, "FeedDetachedShell.shell"),
          rc,
        );
      case "permission":
        return opts.renderers.permission(arm.value, rc);
      case "question":
        return opts.renderers.question(arm.value, rc);
      case "coldGate":
        return opts.renderers.coldGate(arm.value, rc);
      case "commandPanel":
        return opts.renderers.commandPanel(arm.value, rc);
      case "commandRefused":
        return opts.renderers.commandRefused(arm.value, rc);
      case "earlierSteps":
        return drawFeedEarlierSteps({
          run: (indicator) => {
            // AT THE FEED'S START there is no older page to ask for: the walk
            // has loaded the steps, and the daemon's removal of this row is on
            // its way. Asking would only answer the start again, in a loop
            // for as long as the indicator stays in view.
            if (walkEdge === "atStart") {
              log.debug("an earlier-steps indicator was sighted with the feed at its start; nothing older is asked for", {
                operation: "feed.earlier-steps-at-start",
                context: { feed: feedName(), turn: row.turn?.value ?? "none" },
              });
              return;
            }
            walkOlder(indicator, "feed.earlier-steps");
          },
          attach: (indicator) => walkFaces.add(indicator),
        });
      case "mergeTab":
        // INSIDE a merge bubble the strip consumes these and this path is never
        // reached. On any other feed the tab is still a row the daemon served,
        // and dropping it would hide a phase of a real run — so it draws as its
        // own row through the same badge and body the strip uses.
        return drawFeedMergeTabRow(row, arm.value, subfeed, rc);
      case "child":
        throw new MalformedView(
          "FeedRow.row.child",
          "a bubble row reached the ordinary row path",
        );
      case "detachedSubagent":
        throw new MalformedView(
          "FeedRow.row.detached_subagent",
          "a bubble row reached the ordinary row path",
        );
      case "shellHead":
        throw new MalformedView(
          "FeedRow.row.shell_head",
          "a bubble row reached the ordinary row path",
        );
      default:
        return unreachableArm("FeedRow.row", armName(arm));
    }
  }

  /** One unit of synchronous turn progress, by arm. */
  function drawActivity(
    activity: FeedTurnActivity,
    rc: RowContext,
  ): HTMLElement {
    const unit = requireCase(activity.unit, "FeedTurnActivity.unit");
    switch (unit.case) {
      case "response":
        return opts.renderers.response(unit.value, rc);
      case "simpleToolCall":
        return opts.renderers.simpleToolCall(unit.value, rc);
      case "skill":
        return opts.renderers.skill(unit.value, rc);
      case "hook":
        return opts.renderers.hook(unit.value, rc);
      case "artifact":
        return opts.renderers.artifact(unit.value, rc);
      case "plan":
        return opts.renderers.plan(unit.value, rc);
      case "findings":
        return opts.renderers.findings(unit.value, rc);
      case "chessBoard":
        return opts.renderers.chessBoard(unit.value, rc);
      case "subagentResult":
        return opts.renderers.subagentResult(unit.value, rc);
      case "fixGate":
        return opts.renderers.fixGate(unit.value, rc);
      case "hotReload":
        return opts.renderers.hotReload(unit.value, rc);
      case "merge":
      case "subagent":
        throw new MalformedView(
          `FeedTurnActivity.unit.${unit.case}`,
          "a bubble unit reached the ordinary row path",
        );
      default:
        return unreachableArm("FeedTurnActivity.unit", armName(unit));
    }
  }

  /**
   * The identity attributes every row element carries.
   *
   * TOLERANT OF AN UNREADABLE ARM ON PURPOSE: the chrome is what carries the
   * row's identity to the reader and to the integration suite, and a row whose
   * BODY cannot be drawn still has an id and still occupies its place. The
   * refusal happens where the body is drawn, and produces the placeholder.
   *
   * The ID is the exception — it is the upsert key, so a row without one cannot
   * be held at all and the refusal is the whole row's.
   */
  function applyRowAttributes(el: HTMLElement, row: FeedRow): void {
    el.setAttribute(
      FEED_ROW_ATTRIBUTE,
      requireMessage(row.id, "FeedRow.id").value,
    );
    el.setAttribute("data-row-kind", row.row.case ?? "malformed");
    // THE SELECTION'S SHARE OF THE ROW (bubble-selection.ts): whether the
    // selection governs its bubble, and whether the daemon says it can be
    // selected now. Restated on every push, so a response gains it as it lands.
    stampSelection(el, row, opts.feed === "root");
    if (row.row.case === "activity" && row.row.value.unit.case !== undefined) {
      el.setAttribute("data-unit", row.row.value.unit.case);
    }
    if (row.turn !== undefined) {
      el.setAttribute("data-turn", row.turn.value);
      // THIS PAGE'S OWN SUBMISSION, claimed from the TurnId `SubmitPrompt`
      // minted here and echoed back on the row — never guessed from the text.
      if (isOwnTurn(row.turn)) el.setAttribute("data-mine", "true");
      else el.removeAttribute("data-mine");
      return;
    }
    // A RE-PUSH THAT NAMES NO TURN CLEARS THE OLD CLAIM: the element is reused
    // across upserts, so a turn left on it would attribute the row by a stamp
    // the daemon no longer states.
    el.removeAttribute("data-turn");
    el.removeAttribute("data-mine");
  }

  /** The compact stand-in for a row this build could not draw. */
  function malformedPlaceholder(err: MalformedView, row: FeedRow): HTMLElement {
    reportMalformed(err, row);
    const el = document.createElement("div");
    el.className = "row-malformed";
    el.setAttribute("data-arm", "malformed");
    el.textContent = `unreadable row at ${err.path}`;
    return el;
  }

  /** Record and report ROW's malformed view ERR, through the feed's one channel. */
  function reportMalformed(err: MalformedView, row: FeedRow): void {
    log.error("a feed row could not be drawn: {message}", {
      operation: "feed.row-malformed",
      context: {
        feed: feedName(),
        row: row.id?.value ?? "unset",
        path: err.path,
        detail: err.detail,
      },
    }, { message: err.message });
    opts.ctx.failures.report(frameUndecodable(err.detail, err.path));
  }

  /**
   * THE ROW'S HOVER STAMP, recorded on its element on every push of it
   * (hover-stamp.ts): the one recorder every hoverable kind goes through,
   * whatever the row draws. A malformed stamp is refused and reported as the
   * feed reports any malformed view; the row keeps no stamp and its card
   * still draws.
   */
  function recordHover(el: HTMLElement, row: FeedRow): void {
    try {
      recordRowHover(el, row);
    } catch (err) {
      if (!isMalformedView(err)) throw err;
      reportMalformed(err, row);
    }
  }

  // ---- the walk ---------------------------------------------------------

  /**
   * THE ONE WAY A FACE OF THE WALK ASKS FOR THE PAGE ABOVE: the "load previous
   * page" control and every earlier-steps indicator call it, AT being the face
   * that asked (its refusal is drawn beside it) and OPERATION naming the face
   * to the malformed-answer guard. Every face is disabled at once, before the
   * queued step runs.
   */
  function walkOlder(at: Control, operation: string): void {
    olderPending += 1;
    walkFaces.setLoading(true);
    // THE FEED HOLDS STILL FROM THE ASK UNTIL THE PAGE SETTLES (scroll.ts
    // createWalkHold), and the hold outlasts it until the reader's gesture is
    // over, so the flick that asked never carries on into the landed rows.
    const hold = opts.scroll?.hold;
    hold?.begin();
    const walked = serializeWalk(() => loadOlder(at)).finally(() => hold?.end());
    void guardMalformed(opts.ctx, operation, walked);
  }

  /**
   * Ask for the page above the oldest row this feed holds; a feed holding no
   * row (its opening was served none) asks for the newest page instead. A
   * refusal is drawn beside AT, the face that asked, and every face rests,
   * whatever the answer was (an unreadable one included). Only a page that
   * placed rows rearms the walk's faces.
   */
  async function loadOlder(at: Control): Promise<void> {
    const oldest = oldestHeld();
    log.info("walking one page older", {
      operation: "feed.load-older",
      context: {
        feed: feedName(),
        oldest_held: oldest?.key ?? "none",
        asked_by: at === loadMore ? "load previous page" : "earlier steps",
      },
    });
    clearRefusals();
    let page: FeedPage | null;
    try {
      page = await askFeedPage(
        oldest === undefined ? { case: "first" } : { case: "olderThan", oldestHeld: oldest },
        (arm, text) => {
          at.after(refusalAt(arm, text));
        },
      );
    } finally {
      olderPending -= 1;
      releaseLoadMore();
    }
    if (page === null) return;
    applyPage(page, "prepend");
    // AN ANSWER THAT PLACED NO ROW IS NOT REARMED, as a refusal is not: a
    // daemon with no source up serves nothing older and keeps the walk open,
    // and a face still in view would ask it again at once, in a loop. The
    // walk waits for the reader's click, or for a face to come into view anew.
    const result = page.result;
    if (result.case === "success" && result.value.rows.length === 0) {
      log.info("an older page served no row; the walk waits for the reader rather than asking again", {
        operation: "feed.load-older-empty",
        context: { feed: feedName(), edge: walkEdge ?? "none" },
      });
      return;
    }
    walkFaces.rearm();
  }

  /**
   * Ask the daemon for one page of this feed (`FeedPageAsk`). A request that
   * never reached the daemon, or that it refused, is handed to REFUSED —
   * drawn at the "load previous page" control unless the asker says
   * otherwise — and answers null. A request refused as PLANNED
   * (`isPlannedRefusal`: the page's quiet window, a workspace handed away, a
   * withheld call) is the `planned` arm, which `callUnary` has already
   * recorded at INFO, never the `transport` one.
   */
  async function askFeedPage(
    ask: FeedPageAsk,
    refused: (arm: FeedPageRefusalArm, text: string) => void = (arm, text) => {
      loadMore.after(refusalAt(arm, text));
    },
  ): Promise<FeedPage | null> {
    let response: GetFeedPageResponse;
    try {
      response = await callUnary(
        opts.ctx,
        "GetFeedPage",
        (client) => client.getFeedPage(buildGetFeedPageRequest(opts.ctx.workspace, feedId(), ask)),
        GetFeedPageResponseSchema,
      );
    } catch (err) {
      if (isPlannedRefusal(err)) {
        refused("planned", "the workspace is moving to another daemon");
        return null;
      }
      refused("transport", "the daemon could not be reached");
      return null;
    }
    const result = requireCase(response.result, "GetFeedPageResponse.result");
    switch (result.case) {
      case "success":
        return result.value;
      case "error":
        // A transport failure is logged by callUnary; a refusal the daemon
        // answered is logged here, once, by the layer that asked.
        log.info("GetFeedPage was refused: {cause}", {
          operation: "feed.page-refused",
          context: { feed: feedName(), arm: result.value.cause.case ?? "unset" },
        }, { cause: result.value.cause.case ?? "unset" });
        refused("error", "older pages are not available");
        return null;
      default:
        return unreachableArm("GetFeedPageResponse.result", armName(result));
    }
  }

  /**
   * Rest every face of the walk again unless an older page, a walk to a row or
   * a re-anchor still holds it.
   */
  function releaseLoadMore(): void {
    walkFaces.setLoading(olderPending > 0 || throughRunning > 0 || reanchoring > 0);
  }

  /**
   * A COMPACTION THAT ARRIVES ON AN OPEN FEED RE-READS THE EDGE AT ITS DIVIDER.
   *
   * The rows above the divider were just dropped from the screen, but the
   * daemon still serves them to a reader paging back (owner ruling,
   * 2026-10-10); the divider is now the oldest held row, so "load previous
   * page" asks for exactly the rows above it. Whether any exist is the
   * daemon's to say: a fresh opening (`GetFeedPage` `first`) is asked for
   * after the divider was placed, so it starts at that divider, and only its
   * EDGE is taken. "load previous page" is held disabled until it lands.
   */
  async function reanchorAtCompaction(divider: string): Promise<void> {
    log.info("a compaction arrived; the walk starts again at its divider", {
      operation: "feed.walk-reanchor",
      context: { feed: feedName(), row: divider },
    });
    clearRefusals();
    let answer: FeedPage | null;
    try {
      answer = await askFeedPage({ case: "first" });
    } finally {
      reanchoring -= 1;
      releaseLoadMore();
    }
    if (answer === null) return;
    const page = requireCase(answer.result, "FeedPage.result");
    switch (page.case) {
      case "success":
        applyEdge(page.value);
        log.info("the walk now starts at the compaction's divider", {
          operation: "feed.walk-reanchored",
          context: { feed: feedName(), row: divider, edge: walkEdge ?? "none" },
        });
        walkFaces.rearm();
        return;
      case "error":
        drawPageError(page.value);
        announce();
        return;
      default:
        unreachableArm("FeedPage.result", armName(page));
    }
  }

  /**
   * The walk to ONE row: `LoadFeedThrough` streams every older page between
   * the oldest loaded page and the page holding TARGET, then ends with
   * `reached` or `error`. It begins above the oldest held row, so walks are
   * serialized (a second request waits for the first) and the "load previous
   * page" control is disabled while one runs: two asks from one oldest row
   * would load the same pages twice.
   */
  function loadThrough(target: FeedId): Promise<LoadThroughOutcome> {
    return serializeWalk(() => runLoadThrough(target));
  }

  /**
   * Run STEP after every walk request already queued, so no two of them —
   * an older page, a walk to a row, a re-read of the edge at a compaction, a
   * reopen — are ever in flight together, and each asks from the oldest row the one
   * before it left held.
   */
  function serializeWalk<T>(step: () => Promise<T>): Promise<T> {
    const run = throughTail.then(step);
    throughTail = run.then(
      () => undefined,
      () => undefined,
    );
    return run;
  }

  async function runLoadThrough(target: FeedId): Promise<LoadThroughOutcome> {
    log.info("walking older pages through a target row", {
      operation: "feed.load-through",
      context: { feed: feedName(), target: target.value },
    });
    clearRefusals();
    throughRunning += 1;
    walkFaces.setLoading(true);
    let outcome: LoadThroughOutcome;
    try {
      outcome = await consumeLoadThrough(target);
    } finally {
      throughRunning -= 1;
      releaseLoadMore();
    }
    if (outcome === "reached") walkFaces.rearm();
    return outcome;
  }

  async function consumeLoadThrough(
    target: FeedId,
  ): Promise<LoadThroughOutcome> {
    if (opts.ctx.isQuiesced()) {
      log.warn("LoadFeedThrough was not sent: the workspace has moved", {
        operation: "feed.load-through-quiesced",
        context: { target: target.value },
      });
      reportClientFailure(
        "unary_transport",
        "LoadFeedThrough: transferring to the new daemon",
      );
      return "failed";
    }
    let pages = 0;
    try {
      for await (const frame of opts.ctx.client.loadFeedThrough(
        buildLoadFeedThroughRequest(opts.ctx.workspace, target, oldestHeld()),
      )) {
        assertNoUnknownFields(LoadFeedThroughResponseSchema, frame);
        const arm = requireCase(
          frame.frame,
          "LoadFeedThroughResponse.frame",
        );
        switch (arm.case) {
          case "page":
            pages += 1;
            applyPage(arm.value, "prepend");
            break;
          case "reached":
            log.info("the walk reached its target", {
              operation: "feed.load-through-reached",
              context: { target: target.value, pages },
            });
            return "reached";
          case "error": {
            const cause = requireCase(
              arm.value.cause,
              "LoadFeedThroughError.cause",
            );
            // THE DAEMON PUBLISHES THE FOOTER LINE for a target-scoped error;
            // this end only records what it was told.
            log.warn("the daemon could not walk to the target row", {
              operation: "feed.load-through-refused",
              context: { target: target.value, pages, arm: cause.case },
            });
            return "failed";
          }
          default:
            return unreachableArm(
              "LoadFeedThroughResponse.frame",
              armName(arm),
            );
        }
      }
    } catch (err) {
      if (isMalformedView(err)) throw err;
      const connectError = ConnectError.from(err);
      log.error(
        "LoadFeedThrough failed at the transport: {message}",
        {
          operation: "feed.load-through-transport-failure",
          context: {
            target: target.value,
            pages,
            code: connectError.code,
            cause: connectError.rawMessage,
          },
        }, { message: connectError.message },
      );
      reportClientFailure(
        "unary_transport",
        `LoadFeedThrough: ${connectError.rawMessage}`,
      );
      return "failed";
    }
    // The stream ended with no terminal frame: the contract says exactly one.
    throw new MalformedView(
      "LoadFeedThroughResponse.frame",
      "the stream ended without a terminal reached or error frame",
    );
  }

  /** Drop whatever a previous walk's refusal left beside the control. */
  function clearRefusals(): void {
    for (const stale of childrenMatching(opts.host, ".refusal"))
      stale.remove();
    // A REFUSAL DRAWN BESIDE AN EARLIER-STEPS INDICATOR stands inside its row.
    for (const face of walkFaces.controls()) {
      const beside = face.nextElementSibling;
      if (beside?.matches(".refusal") === true) beside.remove();
    }
  }

  /** Keep the tail on screen while a named cause's follow stands. */
  function followTail(): void {
    opts.scroll?.tail.follow();
  }

  // ---- presentation the client owns -------------------------------------

  /**
   * The rolling highlight: the NEWEST user prompt wears the marker and every
   * older one loses it. Client presentation, unchanged by the port — nothing
   * about the message that now carries prompts suggests it should move.
   */
  function markLatestPrompt(): void {
    let latest: HTMLElement | null = null;
    for (const id of order) {
      const state = states.get(id);
      if (state?.row.row.case === "userPrompt") latest = state.element;
    }
    for (const el of queryAll<HTMLElement>(opts.host,
      "[data-latest-prompt]",
    )) {
      if (el !== latest) el.removeAttribute("data-latest-prompt");
    }
    latest?.setAttribute("data-latest-prompt", "true");
  }

  /**
   * A RE-PUSH THAT CHANGES ONLY WHAT THE CARD DOES NOT DRAW DRAWS NOTHING: a
   * prompt's `working` and `awaitingUser` flags, and any row's hover stamp,
   * which the footer reads off the row's element (hover-stamp.ts) and the
   * caller records.
   *
   * Whether a prompt's turn is still working, and whether it is waiting on the
   * user, are the daemon's facts (`FeedUserPrompt.working`/`.awaitingUser`,
   * `FeedAgentPrompt.working`/`.awaitingUser`). The daemon RE-PUSHES the
   * prompt row on the turn's terminal, and when one of the turn's asks opens
   * or settles, and the bubble draws neither flag: a re-push that changes
   * nothing else is adopted HERE, into the held row alone. Redrawing the prompt
   * for it would rebuild its text and lose the reader's scroll inside a long
   * one, for a change that shows nothing.
   *
   * Answers whether the re-push was adopted. Anything else about the row
   * changing, or a row not yet drawn, takes the ordinary redraw.
   */
  function adoptInPlace(held: RowState, row: FeedRow): boolean {
    if (held.dirty) return false;
    const prompt = isPromptRow(row) && isPromptRow(held.row);
    // A non-prompt row's identical re-push is no adoption: only a changed
    // stamp is the fact a redraw would be wasted on.
    if (!prompt && sameHover(held.row, row)) return false;
    if (!equals(FeedRowSchema, withUndrawnFactsOf(held.row, row), row))
      return false;
    held.row = row;
    log.debug(prompt ? "adopted a prompt row's flags in place" : "adopted a row's hover stamp in place", {
      operation: prompt ? "feed.prompt-flags-adopted" : "feed.hover-adopted",
      context: {
        feed: feedName(),
        row: requireMessage(row.id, "FeedRow.id").value,
      },
    });
    return true;
  }

  // ---- lookups ----------------------------------------------------------

  function findRowElement(id: FeedId): HTMLElement | null {
    return states.get(id.value)?.element ?? null;
  }

  function bubbles(): readonly BubbleLike[] {
    const found: BubbleLike[] = [];
    for (const state of states.values()) {
      if (state.bubble !== null) found.push(state.bubble);
    }
    return found;
  }

  function feedId(): FeedId | undefined {
    return opts.feed === "root" ? undefined : opts.feed;
  }

  function feedName(): string {
    return opts.feed === "root" ? "root" : opts.feed.value;
  }

  function dispose(): void {
    if (disposed) return;
    disposed = true;
    walkFaces.dispose();
    bodyHandle.dispose();
    clearRows();
    listeners.clear();
    opts.host.replaceChildren();
  }
}

/**
 * ROW's place in its feed: the daemon's `FeedRow.order` key, verbatim.
 *
 * REQUIRED on every row a page or a push carries, a removal included; a row
 * without it, or with an empty key, is a malformed view — refused, never
 * defaulted to where it happened to arrive.
 */
/**
 * THE ONE WAY A ROW LEAVES THE FEED: its bubble's sub-feed is disposed, its
 * clocks stop, and its element leaves the document. Every drop (a removal, the
 * truncation above a separation, a repaint from a fresh page) goes through
 * here, so none can leave a clock ticking or a sub-feed open behind it.
 */
export function discardRow(state: { bubble: BubbleLike | null; element: HTMLElement }): void {
  state.bubble?.dispose();
  stopTicking(state.element);
  state.element.remove();
}

export function orderKeyOf(row: FeedRow): string {
  const key = requireMessage(row.order, "FeedRow.order").key;
  if (key === "")
    throw new MalformedView(
      "FeedRow.order.key",
      "a feed row's order key is empty",
    );
  return key;
}

/** Whether ROW is a prompt, a person's or an agent's. */
function isPromptRow(row: FeedRow): boolean {
  return row.row.case === "userPrompt" || row.row.case === "agentPrompt";
}

/**
 * Whether ROW, placed live for the FIRST time, is a prompt the person just
 * sent. Read off the row alone: a user prompt the daemon marks `working`, which
 * it sets from the prompt's first draw until its turn's terminal. The flag is
 * what keeps a terminal re-push (published with `working` unset) of a prompt
 * this feed never drew, one scrolled out of the newest page, from counting as
 * a send.
 */
function isSentPrompt(row: FeedRow): boolean {
  return row.row.case === "userPrompt" && row.row.value.working;
}

/**
 * A copy of ROW carrying what FROM states that no card draws: its hover stamp
 * and, between two prompt rows, its turn flags (`working`, `awaitingUser`), so
 * a re-push differing from ROW only in those compares equal to the copy.
 */
function withUndrawnFactsOf(row: FeedRow, from: FeedRow): FeedRow {
  const copy = clone(FeedRowSchema, row);
  copy.hover = from.hover === undefined ? undefined : clone(FeedHoverStampSchema, from.hover);
  if (
    (copy.row.case === "userPrompt" && from.row.case === "userPrompt") ||
    (copy.row.case === "agentPrompt" && from.row.case === "agentPrompt")
  ) {
    copy.row.value.working = from.row.value.working;
    copy.row.value.awaitingUser = from.row.value.awaitingUser;
  }
  return copy;
}

/** Whether rows A and B state the same hover stamp. */
function sameHover(a: FeedRow, b: FeedRow): boolean {
  return sameOptional(FeedHoverStampSchema, a.hover, b.hover);
}

/** Whether this row's arm is a bubble — a sub-feed with a collapsed head. */
export function isBubbleRow(row: FeedRow): boolean {
  if (row.row.case === "detachedSubagent") return true;
  // A detached shell HEAD is a canonical bubble: its spool streams on the
  // sub-feed its FeedId addresses (the detached_shell BODY row rides there).
  if (row.row.case === "shellHead") return true;
  // A child's bubble: its sub-feed is the child workspace's own root feed.
  if (row.row.case === "child") return true;
  if (row.row.case !== "activity") return false;
  return (
    row.row.value.unit.case === "subagent" ||
    row.row.value.unit.case === "merge"
  );
}

/** The refusal drawn beside the control that made the call. */
/**
 * Why a `GetFeedPage` ask came back with no page: it never reached the daemon
 * (`transport`), the daemon refused it (`error`), or it was refused as part of
 * a planned move of the workspace (`planned`, `isPlannedRefusal`).
 */
type FeedPageRefusalArm = "transport" | "error" | "planned";

function refusalAt(arm: string, text: string): HTMLElement {
  const el = document.createElement("span");
  el.className = "refusal";
  el.setAttribute("data-arm", arm);
  el.textContent = text;
  return el;
}

/**
 * A tone from the wire, validated against the shared vocabulary.
 *
 * The page error's tone is a STRING rather than an arm, so this is one of the
 * few places a colour is not already typed by the schema; the file is
 * authoritative, and a tone outside it is refused rather than dropped into a
 * `.tone-` rule that does not exist.
 */
function headlineToneClass(tone: string): string {
  if (!TOPBAR_TONES.includes(tone)) {
    throw new MalformedView(
      "FeedPageErrorHeadline.tone",
      `tone '${tone}' is not one of render-colors.json#topbar_tones`,
    );
  }
  return toneClass(tone as Color);
}
