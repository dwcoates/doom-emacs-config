/**
 * sidebar — the workspaces rail: THE ONE GLOBAL STREAM, drawn whole.
 *
 * `WatchWorkspaceRoster` carries no workspace. Every webview — one per
 * workspace — watches the same roster, and the daemon's stream order is the
 * only order, because there is no outside publisher to reconcile against. The
 * roster is FOUR STREAMS on one push (`roster-streams.ts`): a stream a push
 * carries replaces the one held, and the workspaces stream's rows arrive
 * apart from its tree, only the ones that changed. A workspace that left is
 * simply absent from the next tree, and deletion is node omission, never an
 * event. Every part of a push is applied before anything is drawn, and a
 * frame draws only the streams that changed since the last draw.
 *
 * THE RAIL SHIPS HIDDEN and reveals itself on its FIRST PUSH, so a session
 * that never receives a roster keeps the single-column layout instead of
 * reserving a fifth of the window for an empty dock.
 *
 * NOTHING ABOUT THE VIEW IS LOCAL. Which sections are folded and which rows
 * have their detail open are the daemon's, carried
 * on the roster push, so the sidebar looks the same in every workspace's page
 * (owner rulings, 2026-10-06; `view.ts`). A page that still carries the
 * preferences it once stored in `localStorage` starts from the daemon's view
 * instead, says so once at INFO, and drops what it stored.
 */
import { installVersionPopup } from "./memory.js";
import { installVersionTint, type SidebarNotices } from "./notices.js";
import type { PopupMirror } from "../host/sidebar-popups.js";
import { WatchWorkspaceRosterResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_workspace_roster_pb";
import { createDrawnStatusLog } from "../drawn-status.js";
import { createLogger } from "../log.js";
import { createSelectionPaint, type RecordSidebarLatency } from "./selection-paint.js";
import { drawTimingEnv, timeRosterDraw, type DrawTimingEnv, type MarkPhase, type RosterDrawCounts, type RosterDrawOutcome } from "./draw-timing.js";
import type { AppContext, DaemonContext } from "../rpc/context.js";
import type { WorkspaceRef } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { requireMessage } from "../rpc/strict.js";
import { watchStream } from "../rpc/streams.js";
import { WINDOW_TIMERS, type Timers } from "../timers.js";
import { AttentionRegistry } from "./attention.js";
import { createDropdowns } from "./dropdowns.js";
import { createRowMenus } from "./row-menu.js";
import { createRowHover } from "./row-hover.js";
import { createDeploysFold, installDeploysFoldReset } from "./deploys-fold.js";
import { createMergedPages } from "./merged-pages.js";
import { applyOrReopen, createRosterIntake, rosterPushOf, type RosterStreams } from "./roster-streams.js";
import { openScope } from "./scope.js";
import { createMidDeploy, incumbentRoster } from "./mid-deploy.js";
import { drawRosterShownSection } from "./section-heading.js";
import { installSectionResize } from "./section-resize.js";
import { installSidebarTextZoom } from "./text-zoom.js";
import { pagePresence } from "../presence.js";
import { RAIL_ON_SCREEN } from "./sidebar-text-scale.js";
import { pageFocusLeft, type FocusLeft } from "../focus-left.js";
import { installTransients } from "./transients.js";
import { createArrangeHold } from "./arrange.js";
import { createSidebarView } from "./view.js";
import type { RailContext } from "./context.js";
import { disposeWorkspaceRoster, drawWorkspaceRosterCounted, rosterDrawChanged } from "./roster.js";
import { nextFrame, oncePerFrame } from "../frame.js";
import { guardMalformedNow } from "../rpc/guard.js";
import { paintCurrent, placeOpenRowDetails } from "./row.js";
import { SPACE_LEAD_ATTRIBUTE } from "./row-slots.js";
import { installBandFit } from "./band-fit.js";
import { createAppSwitcher, disposeThreadList, drawThreadList, showsChat, type AppSwitcher } from "./threads.js";
import { applySearch, createRailSearch, type RailSearch } from "./search.js";
import { createChatSearch } from "./chat-search.js";
import { createSelectionEdge } from "./selection-edge.js";
import { installWallPhase, type WallPhaseEnv } from "./wall-phase.js";
import { createUnseenGate, unseenEnv, type UnseenEnv } from "./unseen.js";
import { placeChildren, queryAll } from "../dom.js";
import { createSelectionFade } from "./selection-fade.js";
import { createFoldFade } from "./fold-fade.js";
import { createRailScrollKeep } from "./scroll-keep.js";
import { createSelectionScroll, RAIL_BODY_CLASS } from "./selection-scroll.js";
import {
  RosterAppSwitcherSchema,
  RosterCurrentWorkspaceSchema,
  RosterVersionSchema,
  type RosterAppSwitcher,
  type RosterCurrentWorkspace,
  type RosterVersion,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { equals } from "@bufbuild/protobuf";
import { sameOptional } from "../rpc/optional-equal.js";

const log = createLogger("webapp.sidebar.sidebar");

/** What every mount answers with. */
export interface Handle {
  dispose(): void;
}

/** The webhost's sidebar, which the webhost also tells what it shows. */
export interface WebhostSidebarHandle extends Handle {
  /**
   * The webhost now shows workspace ID's page: move the highlight to its row
   * now, without waiting for the daemon's roster (owner ruling, 2026-10-17).
   */
  markShown(id: string): void;
}

/**
 * The `localStorage` key the rail's preferences lived under before the view
 * was the daemon's. Read only to retire it.
 */
export const PREFS_KEY = "agent-repl.sidebar";

/** What a mount may have injected, for a suite that drives the cadence. */
export interface SidebarDeps {
  /**
   * Where the retired preferences may linger. Defaults to the page's
   * `localStorage`.
   */
  storage?: Storage | null;
  /** The blink timers. Defaults to the page's own. */
  timers?: Timers;
  /**
   * Told when this page's workspace becomes the selected one
   * (`selection-edge.ts`): the feed returns to its tail. Omitted by a mount
   * with no feed to move.
   */
  workspaceSelected?: () => void;
  /**
   * What the wall-clock seek of the rail's looping animations reads
   * (`wall-phase.ts`). Defaults to the page.
   */
  wallPhase?: WallPhaseEnv;
  /** What the unseen gate reads (`unseen.ts`). Defaults to the page. */
  unseen?: UnseenEnv;
  /** What a roster draw's timing reads (`draw-timing.ts`). Defaults to the page's clock and `frame`. */
  drawTiming?: DrawTimingEnv;
  /** Schedules a callback for the next animation frame, where a push is drawn. Defaults to the page's. */
  frame?: (callback: () => void) => void;
  /** Where the page hears that the user's focus left it (`focus-left.ts`). Defaults to the page's. */
  focusLeft?: FocusLeft;
}

/**
 * Drop the preferences a page stored before the view was the daemon's.
 *
 * NOTHING IS MIGRATED: the daemon's view stands, and a page's old folds and
 * grouping are not pushed into it. Their presence is said once at INFO, so a
 * reader of the log knows why this page's sidebar changed under them. Every
 * access is guarded: `localStorage` throws outright in some embeddings, and a
 * failure here costs nothing but the tidy-up.
 */
export function retireStoredPrefs(storage: Storage | null): void {
  if (storage === null) return;
  try {
    const stored = storage.getItem(PREFS_KEY);
    if (stored === null) return;
    storage.removeItem(PREFS_KEY);
    log.info("the daemon's sidebar view supersedes the preferences this page stored; they are dropped", {
      operation: "sidebar.prefs.superseded",
      context: { stored },
    });
  } catch (err) {
    log.warn("the sidebar could not retire its stored preferences: {err}", {
      operation: "sidebar.prefs.retire-failed",
      context: { cause: err },
    }, { err: String(err) });
  }
}

/** The page's storage, or null where reaching for it throws. */
function pageStorage(): Storage | null {
  try {
    return globalThis.localStorage;
  } catch (err) {
    log.warn("the sidebar has no usable local storage: {err}", {
      operation: "sidebar.prefs.unavailable",
      context: { cause: err },
    }, { err: String(err) });
    return null;
  }
}

/**
 * Mount the rail on HOST and keep it drawn.
 *
 * The stream is STANDING: it never concludes on its own, so `dispose()` is the
 * only thing that closes it — and closing it stops nothing daemon-side, since
 * the roster is the daemon's whether anyone is watching or not.
 */
export function mountSidebar(host: HTMLElement, ctx: AppContext, deps: SidebarDeps = {}): Handle {
  return mountSidebarIn(host, ctx, { case: "page", ctx }, deps);
}

/**
 * Mount the ONE sidebar the webhost draws for every workspace page.
 *
 * It owns no workspace, so there is no page of its own to be seen or switched
 * to: every push is drawn, and the stream always stands (the webhost is on
 * screen whenever any page is).
 */
export function mountWebhostSidebar(
  host: HTMLElement,
  ctx: DaemonContext,
  deps: WebhostSidebarDeps = {},
): WebhostSidebarHandle {
  return mountSidebarIn(host, ctx, { case: "webhost" }, deps);
}

/** What the sidebar page's rail may have injected, beside the shared deps. */
export type WebhostSidebarDeps = Pick<SidebarDeps, "storage" | "timers" | "wallPhase" | "frame" | "focusLeft" | "drawTiming"> & {
  /** Told once, when the first push reveals the sidebar. */
  revealed?: () => void;
  /** The sidebar document's notices, which tint its version (notices.ts). */
  notices?: SidebarNotices;
  /** Where the open row panels are drawn over the feed (host/sidebar-popups.ts); beside the rows when absent. */
  popupMirror?: PopupMirror;
  /** Where the switch's sidebar latency goes (selection-paint.ts); it is measured but not reported when absent. */
  recordLatency?: RecordSidebarLatency;
  /** Wall-clock Unix milliseconds for the selection's paint; the page's own clock when absent. */
  wallNow?: () => number;
};

/** Where a sidebar is drawn, and what that placement needs. */
type SidebarPlacement =
  /** In a workspace page on its own (dev mode, the webapp's own tests). */
  | { case: "page"; ctx: AppContext }
  /** In the webhost, once for every workspace page. */
  | { case: "webhost" };

function mountSidebarIn(
  host: HTMLElement,
  ctx: DaemonContext,
  placement: SidebarPlacement,
  deps: SidebarDeps & WebhostSidebarDeps,
): WebhostSidebarHandle {
  log.debug("mounting the workspaces rail", { operation: "sidebar.mount", context: { placement: placement.case } });

  retireStoredPrefs(deps.storage === undefined ? pageStorage() : deps.storage);
  const view = createSidebarView();
  const attention = new AttentionRegistry(deps.timers);
  // THE ROSTER IS WHERE A SWITCH TO THIS WORKSPACE IS STATED, whichever path
  // made it, so the one edge every switch crosses is watched here.
  const selectionEdge =
    placement.case !== "page" || deps.workspaceSelected === undefined
      ? null
      : createSelectionEdge(placement.ctx.workspace.id, deps.workspaceSelected);
  /** The workspace the roster last named current. */
  let current: WorkspaceRef | null = null;
  /**
   * THE PAGE ON SCREEN, AHEAD OF THE ROSTER. A switch reaches the webhost's
   * page directly from Emacs, but the rail's highlight waited for the
   * daemon's select, its whole roster, and a full redraw: 82ms after the page
   * typically and 308ms at p90, worse under load (switch bench, 2026-10-17).
   * The webhost now tells the rail which page it shows (`markShown`), the
   * highlight moves at once, and every draw keeps it there until a roster
   * names that workspace current, so a push sent before the daemon took the
   * select never moves it back.
   */
  let shownAhead: string | null = null;

  // THE SELECTED ROW IS SCROLLED INTO ITS SECTION'S VIEW (selection-scroll.ts),
  // once per selection, after a draw has fitted the bands and whenever the
  // webhost moves the highlight ahead of the roster.
  const selectionScroll = createSelectionScroll();
  // A REDRAW NEVER MOVES THE RAIL (scroll-keep.ts): every viewport is read
  // before a draw and put back once the bands are fitted.
  const scrollKeep = createRailScrollKeep();

  const openDetails = new Set<string>();
  const dropdowns = createDropdowns();
  const body = document.createElement("div");
  body.className = RAIL_BODY_CLASS;
  // THE ARRANGEMENT'S OWN ELEMENTS OUTLIVE EVERY PUSH (arrange.ts): the layer
  // a drag's copy and a name popup are drawn in, and the slot a refused
  // arrangement is said in.
  const arrangeLayer = document.createElement("div");
  arrangeLayer.className = "sb-arrange-layer";
  const arrangeStatus = document.createElement("div");
  arrangeStatus.className = "sb-arrange-status";
  const rail: RailContext = {
    ctx,
    view,
    openDetails,
    drawnStatus: createDrawnStatusLog("sidebar row", "sidebar.drawn-status"),
    dropdowns,
    rowHover: createRowHover(dropdowns, openDetails, deps.popupMirror ?? null),
    rowMenus: createRowMenus(dropdowns, deps.popupMirror ?? null),
    attention,
    selectionFade: createSelectionFade(body),
    foldFade: createFoldFade(body),
    shownAhead: () => shownAhead,
    midDeploy: createMidDeploy(),
    arrange: { hold: createArrangeHold((streams) => drawRoster(streams)), layer: arrangeLayer, status: arrangeStatus },
    // A CHANGE IS FITTED AT ONCE: the rows shown or let go are the Deploys
    // band's lines (band-fit.ts). A Recently Merged group folded lets its
    // pages go, and opened loads its first again (merged-pages.ts).
    deploysFold: createDeploysFold(body, () => {
      bandFit.refit();
      rail.mergedPages.foldsChanged();
    }),
    // THE RECENTLY MERGED BAND'S PAGES (merged-pages.ts): a page loaded or
    // let go draws the rail again, through the same frame a push draws in.
    mergedPages: createMergedPages({
      ctx,
      root: body,
      folded: (repository) => rail.deploysFold.mergedFolded(repository),
      changed: () => redraw(),
    }),
  };
  // THE BAND FIT (band-fit.ts): the viewports of the section shown and of
  // the Merge Queue band, re-fitted after every draw and on every resize of
  // the rail or a pane.
  // A RESIZE KEEPS THE SELECTED ROW IN VIEW (selection-scroll.ts): the
  // window resizing shrinks its sections with no push and no switch.
  const bandFit = installBandFit(body, {
    onResized: () => selectionScroll.resized(body),
  });
  // Every viewport's scroll, the reader's or the rail's, notes whether the
  // selected row still shows, which decides whether a resize brings it back.
  // A Recently Merged group's end scrolled into view loads its next page; scrolled back above, it lets the page go.
  body.addEventListener(
    "scroll",
    () => {
      selectionScroll.scrolled(body);
      rail.mergedPages.check();
    },
    true,
  );
  // THE SEARCH NARROWS THE DRAWN ROWS (search.ts): on every keystroke, and
  // again after every push and every row drawn as it came into view, since
  // either draws rows the query has not narrowed.
  // WHETHER CHAT IS SHOWN is the last drawn roster's, and decides whether
  // the search also asks the chats (chat-search.ts).
  let chatShown = false;
  const chatSearch = createChatSearch({
    ctx,
    timers: deps.timers ?? WINDOW_TIMERS,
    root: () => body,
    applied: () => bandFit.refit(),
  });
  const search = createRailSearch((query) => {
    const outcome = applySearch(body, query);
    chatSearch.changed(query, chatShown);
    chatSearch.apply(body);
    log.debug("narrowed the rail to the search", {
      operation: "sidebar.search",
      context: { query, ...outcome },
    });
    bandFit.refit();
  });
  const head = drawRailHead(search, createAppSwitcher(ctx, dropdowns));
  // THE VERSION IS TINTED BY THE SIDEBAR'S OWN WARNINGS AND ERRORS
  // (notices.ts), in the sidebar's own web view.
  const removeVersionTint = deps.notices === undefined ? null : installVersionTint(head.version, deps.notices);
  // A CLICK ON THE VERSION OPENS AGENT-REPL'S MEMORY (memory.ts), naming no
  // workspace. DRAWN OVER THE FEED in the sidebar page, as an open row's
  // panel is.
  installVersionPopup(ctx, head.version, head.element, {
    dropdowns,
    releasedAt: () => head.shownVersion()?.releasedAt,
    mirror: deps.popupMirror ?? null,
  });
  host.replaceChildren(head.element, search.bar, arrangeStatus, body, arrangeLayer);
  // THE RAIL'S LOOPS RUN ON THE WALL CLOCK (wall-phase.ts), so neither a
  // redraw nor a switch to another workspace's page restarts one.
  const wallPhase = installWallPhase(host, deps.wallPhase);

  // A FIXED PANEL DOES NOT TRAVEL WITH ITS ROW. It is anchored to the row's
  // rectangle at the moment it was placed, so anything that moves that
  // rectangle -- a resized window, the rail's own scroller, the feed's, any
  // scroller on the page -- has to place it again. Captured, because a scroll
  // inside a nested scroller does not bubble to the window.
  const replace = (): void => {
    placeOpenRowDetails(body);
    rail.rowHover.mirrorOpen();
    rail.rowMenus.placeOpen();
  };
  window.addEventListener("resize", replace);
  window.addEventListener("scroll", replace, true);
  // ANY CLICK IN THE RAIL OUTSIDE AN OPEN DROPDOWN CLOSES IT (owner ruling,
  // 2026-10-06), empty space included; `dropdowns.ts` is the one rule.
  const dismiss = (event: MouseEvent): void => {
    rail.dropdowns.dismissOutside(event.target);
  };
  host.addEventListener("click", dismiss);
  // THE RAIL LETS GO OF WHAT THE POINTER RAISED (transients.ts) the moment
  // the user leaves it: the page's focus gone, the page hidden, the selection
  // moved. The host, which no draw replaces, also says where the pointer is
  // (row-hover.ts): a row drawn under a resting pointer never sees it leave,
  // but the host sees every move and the pointer leaving the rail.
  const focusLeft = deps.focusLeft ?? pageFocusLeft();
  const transients = installTransients(host, {
    dropdowns,
    rowHover: rail.rowHover,
    focusLeft,
    popupMirror: deps.popupMirror ?? null,
  });
  // EACH MERGE QUEUE AND RECENTLY MERGED GROUP OPENS AGAIN THE MOMENT THE
  // USER IS DONE WITH THE RAIL (deploys-fold.ts): the focus gone from the
  // page, or a workspace outside the groups clicked.
  const removeDeploysFoldReset = installDeploysFoldReset(host, rail.deploysFold, focusLeft);
  // NOTHING RETURNS THE RAIL TO OPEN, NOR FOLDS A SECTION, AS THE FOCUS
  // LEAVES (owner ruling A14): the section shown is the daemon's, picked from
  // the heading's menu alone (`section-heading.ts`). The rules' drag draws
  // through a scope of its own that lives as long as the rail.
  const resizeScope = openScope(rail);
  // THE RULES BETWEEN THE SECTIONS ARE DRAGGED (section-resize.ts, owner
  // request 2026-11-11): each drag paints the heights it asks for and the
  // band fit draws them at once.
  const removeSectionResize = installSectionResize(body, resizeScope.context, () => bandFit.refit());
  // THE RAIL'S TEXT ZOOMS AS THE FEED'S DOES (text-zoom.ts): the daemon's
  // scale, and a trackpad pinch anywhere over the rail. The webhost's rail is
  // always on screen; a page's own rail is on screen while its page is.
  const removeTextZoom = installSidebarTextZoom(ctx, host, placement.case === "webhost" ? RAIL_ON_SCREEN : pagePresence());

  // ONLY A PAGE'S OWN SIDEBAR IS GATED: the webhost's is the one on screen.
  const unseen =
    placement.case === "page"
      ? createUnseenGate(placement.ctx.workspace.id, (roster) => rail.arrange.hold.offer(roster), deps.unseen ?? unseenEnv(placement.ctx.seen))
      : null;
  // THE CLIENT'S COPY OF THE ROSTER (roster-streams.ts), one run's.
  const intake = createRosterIntake();
  const stream = watchStream(ctx, {
    name: "WatchWorkspaceRoster",
    schema: WatchWorkspaceRosterResponseSchema,
    open: (_client, signal) => ctx.streams.watch("roster", {}, signal),
    plannedEnding: (response) => response.push.case === "ending",
    // A run that ended forgets what `current` was: the next run's first push
    // is a baseline, so a reconnect restating it is never taken for a switch.
    // It forgets its streams too: the next run's first push carries them all.
    onEnd: () => {
      intake.reset();
      selectionEdge?.reset();
      rail.arrange.hold.reset();
    },
    onPush: (response) => {
      // A TOP-LEVEL push arm this build cannot draw is forward-compat skew,
      // skipped quietly by the stream pipeline (`rosterPushOf`); a whole push
      // missing a stream is refused whole, and nothing of it is kept. A change
      // the roster held cannot take opens the stream again (its first push is
      // whole) and draws nothing.
      const streams = applyOrReopen(intake, rosterPushOf(response), () => stream.reopen());
      if (streams === null) return;
      const roster = streams.workspaces;
      current =
        roster.current === undefined
          ? null
          : requireMessage(roster.current.workspace, "WorkspaceRoster.current.workspace");
      // THE ROSTER CAUGHT UP with the page on screen: it decides again.
      if (shownAhead !== null && current?.id === shownAhead) {
        log.debug("the roster named the shown workspace current; the rail follows the roster again", {
          operation: "sidebar.shown-confirmed",
          context: { workspace: shownAhead },
        });
        shownAhead = null;
      }
      transients.selected(shownAhead ?? current?.id ?? null);
      // ONLY A SEEN PAGE DRAWS (unseen.ts): an unseen one keeps the newest
      // roster and draws it once when it is seen again.
      // A PUSH WAITS WHILE THE PAGE HOLDS ITS OWN DRAWING of an arrangement
      // it dragged or asked for (arrange.ts), so the moved item is never put
      // back for an instant.
      if (unseen === null) rail.arrange.hold.offer(streams);
      else unseen.offer(streams);
      // EVERY push moves the selection edge, drawn or held, so the edge's
      // baseline is the roster the daemon last stated, not the last one drawn.
      selectionEdge?.observe(roster);
    },
  });

  // AT MOST ONE DRAW PER FRAME, OF THE NEWEST STREAMS (2026-10-15). Pushes
  // arrive in bursts (ten inside one second at a page's boot), and each used
  // to draw at once, so a burst paid for every roster in it while only the
  // last was ever seen. A push now replaces the streams waiting, every
  // snapshot of it already applied (roster-streams.ts), and the frame draws
  // whichever is newest, redrawing only the streams it changed (roster.ts).
  const frame = deps.frame ?? nextFrame;
  // A ROSTER DRAW'S TIMING WAITS ON THE RAIL'S OWN FRAME, so its record is
  // written at the frame the draw itself is drawn in: a test that drains its
  // frames writes it there, never at a real animation frame after it ended.
  const drawTiming = deps.drawTiming ?? drawTimingEnv(frame);
  // THE FIRST PAINT OF EACH SELECT'S SELECTION is recorded beside the page's
  // own (selection-paint.ts), with the switch's sidebar latency.
  const selectionPaint = createSelectionPaint({ wallNow: deps.wallNow ?? (() => Date.now()), frame }, deps.recordLatency);
  /** The newest streams offered to the rail, drawn or still held for their merged pages. */
  let latest: RosterStreams | null = null;
  let disposed = false;
  /** The pushes offered since the last frame drew, and the local events that asked for it (`RosterDrawCause`). */
  let pushes = 0;
  const localCauses = new Set<string>();
  /**
   * The app switcher, version and current workspace the rail last drew, so a
   * push that restates them changes nothing: the current workspace is what
   * the after-draw selection hooks follow.
   */
  let headDrawn: { switcher: RosterAppSwitcher; version: RosterVersion | undefined; current: RosterCurrentWorkspace | undefined } | null = null;

  /** Draw STREAMS on the next frame, replacing any streams still waiting for it. */
  function drawRoster(streams: RosterStreams): void {
    latest = streams;
    pushes += 1;
    schedule();
  }

  /**
   * The Recently Merged pages changed: draw the newest streams again with
   * them. A drawing the arrangement holds is drawn when the hold lets go.
   */
  function redraw(): void {
    if (rail.arrange.hold.holding()) return;
    localCauses.add("merged_pages");
    schedule();
  }

  const schedule = oncePerFrame(frame, () => {
    const newest = latest;
    if (disposed || newest === null) return;
    // The push's stream returned before this frame, so streams the draw
    // finds malformed are filed here, as the stream would have filed them.
    guardMalformedNow(ctx, "sidebar.roster-draw", () => {
      // A PUSH WHOSE MERGED PAGES DO NOT AGREE WITH ITS SUMMARY IS HELD,
      // every stream of it, until they do (merged-pages.ts): the rail never
      // draws a workspace both open and merged, nor in neither.
      const chat = showsChat(requireMessage(newest.workspaces.appSwitcher, "WorkspaceRoster.app_switcher"));
      // THE BAND IS DRAWN ONLY WHILE IT IS THE SECTION SHOWN (`section-heading.ts`).
      const menuPath = "WorkspaceRoster.section_menu";
      // A ROSTER FROM AN INCUMBENT OF AN EARLIER BUILD CARRIES NO MENU, and
      // shows Open (`mid-deploy.ts`).
      const mergedShown =
        !incumbentRoster(newest.workspaces) &&
        drawRosterShownSection(requireMessage(newest.workspaces.sectionMenu, menuPath).shown, `${menuPath}.shown`) === "recentlyMerged";
      if (rail.mergedPages.agree(chat || !mergedShown ? null : newest.recentlyMerged, "RosterPush.recently_merged") === "hold") return;
      const cause = { pushes, local: [...localCauses] };
      pushes = 0;
      localCauses.clear();
      timeRosterDraw(body, placement.case, cause, (mark) => drawRosterNow(newest, mark), drawTiming);
    });
  });

  /**
   * Draw every stream of one push into the rail, marking each phase's end;
   * answers what it changed.
   *
   * A PUSH THAT CHANGED NOTHING THE RAIL DRAWS DRAWS NOTHING (2026-11-23):
   * every push used to run the whole of the rail's after-draw work (the band
   * fit, the scroll keep, the selection follow, every panel's placement),
   * which measured 17ms at the median at a handover however little the push
   * changed. A push whose drawer changed no row, section, slot or placement,
   * and whose head is the one drawn, runs none of it.
   */
  function drawRosterNow(streams: RosterStreams, mark: MarkPhase): RosterDrawOutcome {
    const roster = streams.workspaces;
    // The blink pass brackets the draw: markers are re-attached to the phases
    // already running, and any marker the daemon cleared is forgotten.
    attention.beginPass();
    scrollKeep.capture(body, chatShown ? "chat" : "workspaces");
    // THE TITLE IS THE APP SWITCHER, and the body is the app the roster shows
    // (threads.ts): a thread on screen shows Chat.
    const switcher = requireMessage(roster.appSwitcher, "WorkspaceRoster.app_switcher");
    head.switcher.update(switcher);
    let drawn: HTMLElement;
    const wasChat = chatShown;
    chatShown = showsChat(switcher);
    let counts: RosterDrawCounts | "whole" = "whole";
    if (chatShown) {
      drawn = drawThreadList(requireMessage(roster.threads, "WorkspaceRoster.threads"), rail);
    } else {
      disposeThreadList(rail);
      const draw = drawWorkspaceRosterCounted(streams, rail);
      drawn = draw.element;
      if (!wasChat && !host.hidden && !headChanged(switcher, roster.version, roster.current) && !rosterDrawChanged(draw)) {
        attention.endPass();
        mark("build");
        return "nothing";
      }
      counts = {
        changed_streams: draw.changedStreams,
        sections_drawn: draw.sectionsDrawn,
        rows_drawn: draw.rowsDrawn,
        rows_removed: draw.rowsRemoved,
        rows_moved: draw.rowsMoved,
        repainted: draw.repainted,
      };
    }
    headDrawn = { switcher, version: roster.version, current: roster.current };
    attention.endPass();
    head.showVersion(roster.version);
    mark("build");
    placeChildren(body, [drawn]);
    mark("mount");
    // THE LAYOUT IS MEASURED ON ITS OWN: the hooks below read rectangles, so
    // the style and layout the mount caused are paid here either way.
    void body.offsetHeight;
    mark("layout");
    applySearch(body, search.query());
    // A detail panel is fixed-positioned so it can leave the rail, which
    // means it can only be measured once it is ON the page: a row drawn
    // already-expanded is placed here, after the draw is in the document.
    placeOpenRowDetails(body);
    // A PANEL DRAWN OVER THE FEED follows its row's new drawing (sidebar-popups.ts),
    // and so does the open verb menu, or goes with its row (row-menu.ts).
    rail.rowHover.mirrorOpen();
    rail.rowMenus.placeOpen();
    // THE FIRST PUSH REVEALS THE RAIL, and nothing else ever does.
    if (host.hidden) {
      host.hidden = false;
      deps.revealed?.();
    }
    // Fitted once the rail is shown, so the band measures the rail it is in.
    bandFit.refit();
    // Restored once the bands are fitted, so a viewport is clamped only by
    // the height the draw leaves it, and before the follow, which may move it.
    scrollKeep.restore(body, chatShown ? "chat" : "workspaces");
    // Followed once the bands are fitted, so it scrolls the viewport they drew.
    selectionScroll.follow(body);
    // Looked at once the viewports stand where they will, so a group's end
    // and its pages are in view or not as the reader sees them.
    rail.mergedPages.check();
    // Seeked once the draw is in the document, where its animations run.
    wallPhase.seek();
    selectionPaint.drawn(roster.current);
    mark("hooks");
    return { drew: counts };
  }

  /** Whether SWITCHER, VERSION or CURRENT differ from what the rail last drew. */
  function headChanged(switcher: RosterAppSwitcher, version: RosterVersion | undefined, current: RosterCurrentWorkspace | undefined): boolean {
    if (headDrawn === null || !equals(RosterAppSwitcherSchema, headDrawn.switcher, switcher)) return true;
    return !sameOptional(RosterVersionSchema, headDrawn.version, version) || !sameOptional(RosterCurrentWorkspaceSchema, headDrawn.current, current);
  }

  return {
    markShown(id: string): void {
      shownAhead = id;
      transients.selected(id);
      let rows = 0;
      // A SPACE'S HEADER IS ITS LEAD'S ROW (`space-header.ts`): the page of a
      // lead shown highlights its header as a row's highlights the row.
      for (const row of queryAll<HTMLElement>(body, `[data-roster-row], [${SPACE_LEAD_ATTRIBUTE}]`)) {
        const highlighted = (row.getAttribute("data-roster-row") ?? row.getAttribute(SPACE_LEAD_ATTRIBUTE)) === id;
        paintCurrent(row, highlighted);
        if (highlighted) rows += 1;
      }
      rail.selectionFade.highlight(id);
      selectionScroll.follow(body);
      log.debug("the webhost showed a page; the rail highlights its row ahead of the roster", {
        operation: "sidebar.shown-ahead",
        context: { workspace: id, rows },
      });
    },
    dispose(): void {
      log.debug("disposing the workspaces rail", { operation: "sidebar.dispose" });
      disposed = true;
      stream.cancel();
      unseen?.dispose();
      bandFit.dispose();
      wallPhase.dispose();
      window.removeEventListener("resize", replace);
      window.removeEventListener("scroll", replace, true);
      host.removeEventListener("click", dismiss);
      transients.dispose();
      removeDeploysFoldReset();
      removeSectionResize();
      removeTextZoom();
      resizeScope.dispose(host);
      rail.mergedPages.dispose();
      removeVersionTint?.();
      rail.rowHover.dispose();
      disposeWorkspaceRoster(rail);
      disposeThreadList(rail);
      chatSearch.dispose();
      attention.dispose();
      host.replaceChildren();
      host.hidden = true;
    },
  };
}

/** The rail's header. */
export interface RailHead {
  element: HTMLElement;
  /** The version's element, whose click opens the memory overview (memory.ts). */
  version: HTMLElement;
  /** State the roster's agent-repl version at the head's right; none hides it. */
  showVersion(version: RosterVersion | undefined): void;
  /** The version the head last stated, none while it states none. */
  shownVersion(): RosterVersion | undefined;
  /** The title, which is the app switcher (threads.ts). */
  switcher: AppSwitcher;
}

/** The rail's header: the search toggle, its title (the app switcher), and the agent-repl version. */
export function drawRailHead(search: RailSearch, switcher: AppSwitcher): RailHead {
  const head = document.createElement("div");
  head.className = "sb-head";
  // THE APPS MENU HANGS FROM THE TITLE'S ANCHOR (threads.ts, styles.css),
  // so the toggle, the title and the version stay adjacent, in drawn order.
  head.append(search.toggle, switcher.element);

  // THE VERSION IS THE DAEMON'S (frontend.v1.WorkspaceRoster.version), drawn
  // verbatim; UNSET until the daemon has resolved one, when nothing is drawn.
  const version = document.createElement("span");
  version.className = "sb-version";
  version.hidden = true;
  head.appendChild(version);
  let shown: RosterVersion | undefined;
  return {
    element: head,
    switcher,
    version,
    shownVersion: () => shown,
    showVersion(next: RosterVersion | undefined): void {
      shown = next;
      version.hidden = next === undefined;
      version.textContent = next?.text ?? "";
    },
  };
}
