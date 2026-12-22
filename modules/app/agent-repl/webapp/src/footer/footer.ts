/**
 * footer — the mount: one standing `WatchFooter` stream, one whole-view redraw
 * per push, and the ONE piece of state this component keeps.
 *
 * THE VIEW IS DRAWN WHOLE, EVERY PUSH. `FooterView` replaces its unit whole and
 * the client accumulates nothing across pushes, so a push rebuilds both the
 * strip and the open panel rather than diffing them. That is also why nothing
 * here remembers a figure between pushes: whatever is not in the current view
 * is not on the screen.
 *
 * THE ONE PIECE OF LOCAL STATE IS WHICH PANEL IS OPEN. Every panel arrives
 * fully resolved on every push and the daemon never learns the selection, so
 * opening one is a redraw and not a round trip. It survives pushes (a redraw
 * must not close a panel the reader opened) and it survives a reload, in
 * `localStorage` per workspace, behind try/catch — a webview-local preference,
 * which R14 allows and which is the only thing this component persists.
 *
 * THE DAEMON MAY MOVE IT, ONCE PER GENERATION. `FooterView.focus` names the
 * panel the daemon wants in front of the reader when detached work starts; the
 * daemon has already picked it, so the name is applied verbatim. It is an EDGE:
 * a push whose generation this page has already applied changes nothing, so
 * between launches the reader's own clicks stand.
 *
 * A SWITCH TO THE WORKSPACE MOVES IT TOO (owner ruling, 2026-10-24). When the
 * host shows the page, the next draw opens the section if any chip has
 * entries and collapses it if none does (`arrivalPanel`). A page the host
 * showed before the footer mounted arrives on its first push.
 *
 * THE PAGE HAS LINES OF ITS OWN, drawn in the activity cell in place of the
 * daemon's (`pageLine`), one at a time, in this order:
 *
 *   1. the workspace's move (moved.ts, owner request, 2026-11-25): the page
 *      went quiet, and nothing updates after it;
 *   2. a live editor notice (editor-notice.ts): a send that was refused or
 *      failed, for five seconds;
 *   3. the hovered bubble's stamp (hover-stamp.ts, owner requests, 2026-10-25
 *      and 2026-11-19), while the pointer is on a bubble the daemon stamped;
 *      the feed hands it over (`showHoverStamp`);
 *   4. a daemon restart, scheduled or under way (restart-line.ts, owner ruling,
 *      2026-12-22), until it is over.
 *
 * With none standing the strip draws a deploy's progress, else the status's own
 * line. None of the four ever reaches the daemon.
 *
 * THE ONE TIMER IS THE EDITOR NOTICE'S END. A notice ends on the client's clock
 * with no push to say so, so the draw that picked it schedules one re-render at
 * that instant (`expiry.ts`), and every draw cancels the last one's first.
 *
 * `onStatus` EXISTS FOR THE COMPOSERS. R7 disables a bubble composer while the
 * footer reads merging, finishing or disconnected, and the footer's stream is the
 * one place that fact arrives — so the status ARM is published to subscribers
 * rather than read back out of the DOM. A subscriber joining late is told the
 * current arm immediately, because a composer mounted mid-merge must not wait
 * for the next push to learn it should be closed.
 */
import { create } from "@bufbuild/protobuf";
import {
  WatchFooterRequestSchema,
  WatchFooterResponseSchema,
  type WatchFooterRequest,
  type WatchFooterResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_footer_pb";
import type { FeedId } from "../../../proto/gen/ts/frontend/v1/feed_pb";
import type { HoverStamp } from "../feed/hover-stamp.js";
import type { FooterExpanded, FooterView } from "../../../proto/gen/ts/frontend/v1/footer_pb";
import type { Handle } from "../failure/local.js";
import { frameUndecodable } from "../failure/sink.js";
import { placeChildren, queryAll } from "../dom.js";
import { stopTicking } from "../feed/ticking.js";
import { createDrawnStatusLog, type DrawnStatus } from "../drawn-status.js";
import { createLogger } from "../log.js";
import { createListeners } from "../listeners.js";
import type { AppContext } from "../rpc/context.js";
import { onClientVerdict, standingClientFailure } from "../rpc/link.js";
import { isMalformedView } from "../rpc/malformed.js";
import { requireCase, requireMessage } from "../rpc/strict.js";
import { watchStream, type StreamHandle } from "../rpc/streams.js";
import type { Presence } from "../presence.js";
import { mountTooltips } from "../tooltip.js";
import {
  arrivalPanel,
  createJumpNotices,
  drawFooterExpanded,
  FOOTER_PANELS,
  shownPanel,
  WORK_ID_ATTRIBUTE,
  type FooterPanel,
} from "./expanded.js";
import { replaceActivityCell } from "./activity-cell.js";
import { createNoticeExpiry } from "./expiry.js";
import {
  drawEditorNoticeActivity,
  EDITOR_NOTICE_WINDOW_MS,
  liveEditorNotice,
  type EditorNotices,
} from "./editor-notice.js";
import { publishCompactionProgress } from "./progress.js";
import { drawClientDisconnectedStrip, drawFooterStrip } from "./strip.js";
import { createStopControls } from "./stop.js";
import { drawHoverStampActivity } from "./hover-stamp.js";
import { drawMovedActivity, type WorkspaceMove } from "./moved.js";
import { drawRestartActivity, type RestartStanding } from "./restart-line.js";

const log = createLogger("webapp.footer.footer");

/** Where the open panel is remembered, per workspace. */
export function panelStorageKey(workspaceId: string): string {
  return `agent-repl.footer.panel.${workspaceId}`;
}

export interface FooterDeps {
  /** The reader picked a detached-work item: scroll to its card (feed.ts). */
  readonly selectDetachedWork: (id: FeedId) => Promise<boolean>;
  /** Whether the host shows this page (`presence.ts`): its shows are switches. */
  readonly presence: Pick<Presence, "shown" | "onChange" | "embedded">;
  /** The editor's composer notices, drawn over the activity line (editor-notice.ts). */
  readonly editorNotices: Pick<EditorNotices, "current" | "subscribe">;
  /** Where the workspace moved, drawn as the standing activity line (moved.ts). */
  readonly workspaceMove: Pick<WorkspaceMove, "current" | "subscribe">;
  /** The daemon restart in play, drawn until it is over (restart-line.ts). */
  readonly restart: Pick<RestartStanding, "current" | "subscribe">;
}

export interface FooterHandle extends Handle {
  /**
   * Observe the status ARM on every push, and immediately on subscribe when a
   * push has already landed. Returns its unsubscriber.
   */
  onStatus(
    fn: (statusCase: string, substatusCase?: string) => void,
  ): () => void;
  /**
   * Show the hovered bubble's STAMP in the activity cell, or give the cell
   * back to the daemon's activity line (null).
   */
  showHoverStamp(stamp: HoverStamp | null): void;
}

/** The stream's request: the workspace, echoed from the page's one ref. */
export function buildWatchFooterRequest(ctx: AppContext): WatchFooterRequest {
  return create(WatchFooterRequestSchema, { workspace: ctx.workspace });
}

/** Mount the footer into HOST. */
export function mountFooter(
  host: HTMLElement,
  ctx: AppContext,
  deps: FooterDeps,
): FooterHandle {
  log.info("mounting the footer", { operation: "footer.mount", context: {} });
  host.setAttribute("data-component", "footer");

  const statusListeners = createListeners<[string, string | undefined]>();
  // THE READER'S WANTED PANEL, or null for a closed section. What the section
  // SHOWS is resolved from it on every draw (`shownPanel`), so a wanted panel
  // with no entries is never drawn empty; `shown` is the last draw's answer,
  // and it is what the strip highlights and what a chip click toggles.
  let selection: FooterPanel | null = readSelection(ctx);
  let shown: FooterPanel | null = null;
  // THE SECOND PIECE OF LOCAL STATE, and for the same reason as the first: it
  // is the reader's, not the daemon's. A stop's answer -- the note, the
  // refusal, the confirm challenge -- is drawn at the control that made the
  // call, and this view is rebuilt on EVERY push. Building the controls here
  // and appending the same elements each draw is what lets an answer survive
  // the push the stop itself caused. See `StopControls`.
  const stops = createStopControls(ctx, () => {
    redraw("footer.stop-answer-redraw-undecodable");
  });
  // THE THIRD: each detached-work row's click outcome, for the same reason.
  // A notice drawn onto the clicked element was gone with the next push; held
  // here, every draw paints it (see `JumpNotices`).
  const notices = createJumpNotices();
  // WHAT THE STRIP DREW, stated on every change of it: the daemon's arm, or
  // the client's own verdict standing over it (see `drawn-status.ts`).
  const drawnStatus = createDrawnStatusLog("footer", "footer.drawn-status");
  // The chips' hover tooltips are owned by the host, which outlives every
  // redraw, so a strip redrawn under a resting pointer keeps its tooltip.
  const tooltips = mountTooltips(host);
  // THE DOCK AND THE OPEN SECTION ARE KEPT ACROSS PUSHES, so the section's own
  // scroll box — the reader's — is never detached and never reset. Only their
  // children are redrawn.
  let dock: HTMLElement | null = null;
  let section: HTMLElement | null = null;
  let divider: HTMLElement | null = null;
  let view: FooterView | null = null;
  // The last focus generation this page applied; see `applyFocus`.
  let appliedFocus: bigint | null = null;
  let statusCase: string | null = null;
  // The substatus arm the last push drew under statusCase, if it has one.
  let substatusCase: string | undefined;
  let disposed = false;
  // A SWITCH TO THIS WORKSPACE NOT YET APPLIED: set by the host's show, and
  // consumed by the next draw that has a view (`applyArrival`). Only a page in
  // the host is ever switched to.
  let arrivalPending = deps.presence.embedded && deps.presence.shown();
  const unsubscribeFromPresence = deps.presence.onChange((_seen, cause) => {
    if (cause !== "host" || !deps.presence.shown()) return;
    arrivalPending = true;
    redraw("footer.arrival-redraw-undecodable");
  });
  // THE FOURTH: the one pending re-render at the drawn editor notice's end.
  const expiry = createNoticeExpiry(ctx.ticker, () => {
    redraw("footer.expiry-redraw-undecodable");
  });
  // A NEW EDITOR NOTICE REDRAWS: nothing else redraws this component between
  // pushes, and the notices come mostly while no push can.
  const unsubscribeFromEditorNotices = deps.editorNotices.subscribe(() => {
    redraw("footer.editor-notice-redraw-undecodable");
  });
  // THE MOVE ARRIVES WHILE THE PAGE GOES QUIET: no push follows it, so the
  // move itself redraws.
  const unsubscribeFromMove = deps.workspaceMove.subscribe(() => {
    redraw("footer.moved-redraw-undecodable");
  });
  // SO DOES A RESTART: it is announced by a daemon about to stop pushing.
  const unsubscribeFromRestart = deps.restart.subscribe(() => {
    redraw("footer.restart-redraw-undecodable");
  });
  // THE FIFTH: the hovered bubble's stamp, standing in for the activity
  // line while the pointer is on its bubble (`showHoverStamp`).
  let hovered: HoverStamp | null = null;

  // THE CLIENT'S OWN VERDICT OVERLAYS THE DAEMON'S (owner ruling, 2026-09-13).
  // Subscribing here rather than polling in `draw` is what makes a verdict
  // REACH the screen: nothing else redraws this component between pushes, and
  // a link that is down produces no pushes by definition.
  // ONLY THE DRAWING. The status ARM published to R7's composer gate stays the
  // daemon's -- see `publishStatus` for why a client verdict must not close a
  // composer.
  const unsubscribeFromVerdict = onClientVerdict(() => {
    redraw("footer.verdict-redraw-undecodable");
  });

  const watch: StreamHandle = watchStream<WatchFooterResponse>(ctx, {
    name: "WatchFooter",
    schema: WatchFooterResponseSchema,
    open: (_client, signal) =>
      ctx.streams.watch("footer", buildWatchFooterRequest(ctx), signal),
    onPush: (response) => {
      view = requireMessage(response.footer, "WatchFooterResponse.footer");
      applyFocus(view);
      draw();
      publishStatus();
      publishProgress();
    },
  });

  return {
    onStatus(
      fn: (statusCase: string, substatusCase?: string) => void,
    ): () => void {
      const unsubscribe = statusListeners.add(fn);
      // A composer mounted after the first push must not wait for the next one.
      if (statusCase !== null) fn(statusCase, substatusCase);
      return unsubscribe;
    },
    showHoverStamp(stamp: HoverStamp | null): void {
      hovered = stamp;
      redraw("footer.hover-stamp-redraw-undecodable");
    },
    dispose(): void {
      if (disposed) return;
      disposed = true;
      log.info("disposing the footer", {
        operation: "footer.dispose",
        context: {},
      });
      unsubscribeFromVerdict();
      unsubscribeFromPresence();
      unsubscribeFromEditorNotices();
      unsubscribeFromMove();
      unsubscribeFromRestart();
      expiry.cancel();
      watch.cancel();
      // The page's compaction line belongs to the stream that just stopped.
      publishCompactionProgress(null);
      // Every clock this component started hangs off the host's subtree.
      stopTicking(host);
      tooltips.dispose();
      host.replaceChildren();
    },
  };

  /**
   * Redraw the whole footer: the strip on top, then the divider, then the open
   * panel under it (owner ruling, 2026-09-13). The strip is the dock's face and
   * the expanded section hangs off its underside, so the section never rises
   * above the strip or overlays it.
   *
   * The DIVIDER is drawn only when a panel is open, because it partitions two
   * sections and a closed footer has one. It is the dock's own child rather
   * than a border on either neighbour, so it spans the dock edge to edge.
   *
   * The old subtree's clock subscriptions are dropped BEFORE it is discarded,
   * or every push would leave one ticking against a detached element.
   */
  function draw(): void {
    if (disposed) return;
    drawView();
    tooltips.refresh();
  }

  /**
   * The page's own line for the activity cell, or null when none stands: the
   * first of the move, a live editor notice, the hovered bubble's stamp and a
   * daemon restart. A notice schedules the one re-render at its end.
   */
  function pageLine(): HTMLElement | null {
    const movedTo = deps.workspaceMove.current();
    if (movedTo !== null) return drawMovedActivity(movedTo, ctx.ticker);
    const notice = liveEditorNotice(deps.editorNotices.current(), ctx.ticker.now());
    if (notice !== null) {
      expiry.schedule(notice.atMs + EDITOR_NOTICE_WINDOW_MS);
      return drawEditorNoticeActivity(notice, ctx.ticker);
    }
    if (hovered !== null) return drawHoverStampActivity(hovered, ctx.ticker);
    const restart = deps.restart.current();
    return restart === null ? null : drawRestartActivity(restart, ctx.ticker);
  }

  /** The body of `draw`: the strip, divider and panel for the last view. */
  function drawView(): void {
    // Whatever the last draw scheduled belongs to the view it drew; this draw
    // schedules its own if it draws a live editor notice.
    expiry.cancel();
    // WHILE A CLIENT VERDICT STANDS IT WINS, and the daemon's last pushed view
    // is not drawn at all. A push landing under a standing verdict is not
    // evidence the link is up -- the footer stream and the verb that failed are
    // different calls -- so the verdict is lifted by `clearClientFailures`,
    // never by a redraw. See `src/rpc/link.ts`.
    const verdict = standingClientFailure();
    const line = pageLine();
    if (view === null) {
      // NOTHING PUSHED YET. With a verdict standing the strip is the client's
      // two cells alone, and a page line alone is its activity cell alone;
      // without either there is nothing to draw at all.
      let row: HTMLElement;
      if (verdict !== null) {
        row = drawClientDisconnectedStrip(verdict.substatus, verdict.activity);
        if (line !== null) replaceActivityCell(row, line);
      } else if (line !== null) {
        row = document.createElement("div");
        row.className = "pfooter-cells footer-strip";
        row.appendChild(line);
      } else {
        return;
      }
      const bare = document.createElement("div");
      bare.className = "pfooter";
      bare.setAttribute("role", "status");
      bare.setAttribute("aria-live", "polite");
      if (verdict !== null) bare.setAttribute("data-client-verdict", verdict.kind);
      bare.appendChild(row);
      stopTicking(host);
      host.replaceChildren(bare);
      dock = null;
      section = null;
      shown = null;
      if (verdict !== null) drawnStatus.note(ctx.workspace.id, verdictDrawnStatus(verdict));
      return;
    }
    const strip = requireMessage(view.strip, "FooterView.strip");
    const expanded = requireMessage(view.expanded, "FooterView.expanded");
    // READ BEFORE ANYTHING IS DRAWN, so a view with no status is refused whole
    // under a client verdict too, whose strip draws no status of the daemon's.
    const status = requireCase(requireMessage(strip.status, "FooterStrip.status").status, "FooterStatus.status");

    if (arrivalPending) applyArrival(expanded);
    const resolved = shownPanel(expanded, selection, stops);
    if (resolved !== shown) {
      log.debug("the footer shows {resolved} panel for the wanted {selection}", {
        operation: "footer.shown-panel",
        context: { wanted: selection, shown: resolved, previous: shown },
      }, { resolved: resolved ?? "no", selection: selection ?? "none" });
    }
    shown = resolved;
    const panel = drawFooterExpanded(
      expanded,
      shown,
      {
        ctx,
        stops,
        notices,
        redraw: draw,
        selectDetachedWork: deps.selectDetachedWork,
      },
      section,
    );
    section = panel;
    notices.prune(drawnRowKeys(panel));
    const stripDeps = { ctx, selection: shown, onSelect: select, stops };
    const stripEl =
      verdict === null
        ? drawFooterStrip(strip, stripDeps)
        : drawClientDisconnectedStrip(verdict.substatus, verdict.activity, {
            strip,
            deps: stripDeps,
          });
    if (line !== null) replaceActivityCell(stripEl, line);

    const target = dock ?? createDock();
    if (verdict !== null)
      target.setAttribute("data-client-verdict", verdict.kind);
    else target.removeAttribute("data-client-verdict");
    const next: HTMLElement[] = [stripEl];
    if (panel !== null) {
      divider ??= drawFooterDivider();
      next.push(divider, panel);
    }
    // Stop what this draw drops, then place what it keeps WITHOUT re-attaching
    // it: the kept section must never leave the document (placeChildren).
    const kept = new Set<Node>(next);
    for (const child of [...target.children]) {
      if (!kept.has(child)) stopTicking(child);
    }
    placeChildren(target, next);
    if (dock !== target || target.parentElement !== host) {
      stopTicking(host);
      host.replaceChildren(target);
    }
    dock = target;
    if (verdict !== null) {
      drawnStatus.note(ctx.workspace.id, verdictDrawnStatus(verdict));
    } else {
      drawnStatus.note(ctx.workspace.id, { arm: status.case, substatus: substatusOf(status.value), source: "daemon" });
    }
  }

  /**
   * Redraw from the last view OUTSIDE a push: a verdict raised or lifted, or a
   * page line starting or ending.
   *
   * A REDRAW OF AN UNREADABLE LAST VIEW IS ONE UNREADABLE FRAME, and it gets
   * the treatment `watchStream` gives one: logged once under OPERATION, filed,
   * and skipped. It cannot be allowed to throw, because the caller is whatever
   * reported or cleared the verdict -- an rpc, whose own answer would then be
   * mislabelled a transport failure by its call site -- or the expiry timer,
   * where a throw would escape as an uncaught error.
   */
  function redraw(operation: string): void {
    if (disposed) return;
    try {
      draw();
    } catch (err) {
      if (!isMalformedView(err)) throw err;
      log.error("the footer's last view could not be redrawn: {detail}", {
        operation,
        context: { path: err.path, cause: err.detail },
      }, { detail: err.detail });
      ctx.failures.report(
        frameUndecodable(err.detail, `FooterView at ${err.path}`),
      );
    }
  }

  /** The dock element, built once and kept for the mount's life. */
  function createDock(): HTMLElement {
    const el = document.createElement("div");
    el.className = "pfooter";
    el.setAttribute("role", "status");
    el.setAttribute("aria-live", "polite");
    return el;
  }

  /**
   * Open a panel, or close it when it is already shown.
   *
   * A second click on the shown chip closes the section: the chip is the only
   * affordance the strip has, so it has to be both the opener and the closer.
   * It is the SHOWN panel that is compared, so a click on the chip the section
   * fell back to closes it, as it reads.
   */
  function select(panel: FooterPanel): void {
    selection = shown === panel ? null : panel;
    log.debug("the footer panel selection is now {selection}", {
      operation: "footer.select-panel",
      context: { panel: selection },
    }, { selection: selection ?? "none" });
    writeSelection(ctx, selection);
    draw();
  }

  /**
   * Open the panel the daemon's focus names, when this page has not applied
   * its generation yet.
   *
   * APPLIED ONCE, THEN THE READER'S. The generation is compared for equality
   * only, never ordered: an unseen one is applied (opening the section if it
   * was closed) and remembered, and a repeat of it is ignored, so a click
   * between launches is never overridden by the pushes that follow it. The
   * choice is persisted exactly as a click's is, so a reload restores it.
   */
  function applyFocus(pushed: FooterView): void {
    const focus = pushed.focus;
    if (focus === undefined || focus.generation === appliedFocus) return;
    const panel: FooterPanel = requireCase(
      focus.panel,
      "FooterExpandedFocus.panel",
    ).case;
    appliedFocus = focus.generation;
    selection = panel;
    log.info("the daemon focused the footer on the {panel} panel", {
      operation: "footer.focus-applied",
      context: { generation: String(focus.generation) },
    }, { panel });
    writeSelection(ctx, selection);
  }

  /**
   * Resolve the wanted panel for a switch to this workspace (`arrivalPanel`),
   * once per show, and persist it as a click's would be.
   */
  function applyArrival(expanded: FooterExpanded): void {
    arrivalPending = false;
    const arrived = arrivalPanel(expanded, selection, stops);
    log.debug("the switch to this workspace wants the {arrived} footer panel", {
      operation: "footer.arrival",
      context: { wanted: arrived, previous: selection },
    }, { arrived: arrived ?? "closed" });
    selection = arrived;
    writeSelection(ctx, selection);
  }

  /** Tell every subscriber which status arm this push carried. */
  function publishStatus(): void {
    // THE CLIENT'S VERDICT IS NOT PUBLISHED TO THE COMPOSER GATE, and that is
    // deliberate. R7 closes the composer on a PUSHED `agent_repl_fault` because
    // the daemon says the session is gone; a client verdict says the last
    // thing this page sent did not arrive -- and the only thing that lifts it
    // is the user sending something that does. Closing the composer over it
    // would take away the retry the strip's own line invites.
    if (view === null) return;
    const strip = requireMessage(view.strip, "FooterView.strip");
    const status = requireMessage(strip.status, "FooterStrip.status");
    const arm = requireCase(status.status, "FooterStatus.status");
    statusCase = arm.case;
    substatusCase = substatusOf(arm.value);
    statusListeners.notify(statusCase, substatusCase);
  }

  /**
   * Republish the compaction line this push carried, for whoever is WAITING on
   * the compaction rather than reading the strip.
   *
   * The cold gate's "compact and resume" latches its card inert for as long as
   * the compaction runs, and the daemon ships its phase line on this view
   * (`FooterView.compaction_progress`), which the strip never draws. Publishing
   * it is what lets that card draw the daemon's sentence instead of composing
   * one of its own or saying nothing at all. Unset publishes `null`: the
   * subscriber then shows nothing.
   */
  function publishProgress(): void {
    if (view === null) return;
    publishCompactionProgress(view.compactionProgress?.text ?? null);
  }
}

/** The notice keys of every jump row PANEL draws, so a gone row's notice goes. */
function drawnRowKeys(panel: HTMLElement | null): ReadonlySet<string> {
  const keys = new Set<string>();
  if (panel === null) return keys;
  const name = panel.getAttribute("data-panel") ?? "";
  for (const row of queryAll(panel, `[${WORK_ID_ATTRIBUTE}]`)) {
    keys.add(`${name}:${row.getAttribute(WORK_ID_ATTRIBUTE) ?? ""}`);
  }
  return keys;
}

/**
 * The single line partitioning the strip from the expanded section.
 *
 * A PRESENTATIONAL ELEMENT and not a border on either neighbour: a border on
 * the section would be inset by whatever padding that section carries, and the
 * ruling asks for a line that spans the footer's full width so the two sections
 * are fully partitioned. It paints `--border-strong`, one step darker than the
 * `--border` the section's own row delimiters take.
 */
export function drawFooterDivider(): HTMLElement {
  const divider = document.createElement("div");
  divider.className = "footer-divider";
  divider.setAttribute("role", "presentation");
  return divider;
}

/**
 * The remembered panel, or null.
 *
 * BEHIND try/catch: a webview with site data disabled throws on the accessor
 * itself, and a lost preference is not worth a footer that fails to mount. A
 * stored value that is not a panel name (an older bundle's spelling, a hand-
 * edited entry) is discarded rather than trusted into the panel switch.
 */
/**
 * Panel names an older build stored and this one no longer draws: the merge
 * tests panel (`mergeTests`), retired when a merge stopped drawing anything in
 * the expanded footer.
 */
export const RETIRED_FOOTER_PANELS: readonly string[] = ["mergeTests"];

export function readSelection(ctx: AppContext): FooterPanel | null {
  try {
    const stored = window.localStorage.getItem(
      panelStorageKey(ctx.workspace.id),
    );
    if (stored === null) return null;
    if (RETIRED_FOOTER_PANELS.includes(stored)) {
      // A PANEL THIS BUILD RETIRED is a preference an older build wrote, not
      // a corrupt one: it is forgotten quietly, so a page that last showed it
      // raises no warning after the deploy that removed it.
      log.debug("forgetting the retired footer panel {stored}", {
        operation: "footer.selection-retired",
        context: {},
      }, { stored });
      window.localStorage.removeItem(panelStorageKey(ctx.workspace.id));
      return null;
    }
    if (!FOOTER_PANELS.includes(stored as FooterPanel)) {
      log.warn("discarding an unrecognized stored footer panel: {stored}", {
        operation: "footer.selection-unrecognized",
        context: {},
      }, { stored });
      return null;
    }
    return stored as FooterPanel;
  } catch (err) {
    log.warn("could not read the footer's panel preference: {err}", {
      operation: "footer.selection-read-failed",
      context: { cause: err },
    }, { err: String(err) });
    return null;
  }
}

/** Remember the panel, or forget it when nothing is open. */
export function writeSelection(
  ctx: AppContext,
  selection: FooterPanel | null,
): void {
  try {
    const key = panelStorageKey(ctx.workspace.id);
    if (selection === null) {
      window.localStorage.removeItem(key);
      return;
    }
    window.localStorage.setItem(key, selection);
  } catch (err) {
    log.warn("could not store the footer's panel preference: {err}", {
      operation: "footer.selection-write-failed",
      context: { cause: err },
    }, { err: String(err) });
  }
}

/** The status the strip draws while the client's own verdict stands. */
function verdictDrawnStatus(verdict: { readonly kind: string }): DrawnStatus {
  return { arm: "disconnected", substatus: verdict.kind, source: "client_verdict" };
}

/**
 * The substatus arm a status arm's message drew, in the generated spelling,
 * or undefined when that arm has no substatus oneof or leaves it unset.
 */
function substatusOf(value: unknown): string | undefined {
  if (typeof value !== "object" || value === null || !("substatus" in value))
    return undefined;
  const substatus = (value as { substatus?: { case?: string } }).substatus;
  return substatus?.case;
}
