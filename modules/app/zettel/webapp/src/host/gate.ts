/**
 * gate — THE WEBHOST'S CHROME VIEW DRAWS THE COLD GATE OF A WORKSPACE WITH NO
 * PAGE LOADED (owner requests, 2026-10-29 and 2026-12-14).
 *
 * A cold-gated workspace's page is unloaded off screen, and the gate must be
 * on screen the instant the workspace is: only the feed may load behind it.
 * So while the workspace has no page, the chrome view (host/host.ts), which
 * Emacs displays in its view window then, draws the gate: the roster carries
 * every open workspace's shown gate (`WorkspaceRoster.cold_gates`), and this
 * draws the shown workspace's in the composer's slot at the view's bottom,
 * through the feed's own card renderer. A workspace whose page is loaded docks
 * its gate in its own page (feed/gate-dock.ts).
 *
 * THE GATE IS THE COMPOSER'S EXACT HEIGHT, BORDER INCLUDED (owner, 2026-10-29
 * and 2026-12-21), ONE HEIGHT FOR EVERY WORKSPACE. Emacs tells it whenever the
 * composer's changes (`Host.setGateHeight`), and tells each workspace whose
 * input window it hides for a gate (`Host.setGateAdmitted`), withdrawing it
 * before the window is back. The gate grows only to fit a selection (the
 * compact submenu) and shrinks back, and never scrolls.
 * The load button ends above the band it measures.
 */
import { create, equals } from "@bufbuild/protobuf";
import {
  FeedColdGateSchema,
  FeedRowSchema,
  type FeedColdGate,
  type FeedId,
} from "../../../proto/gen/ts/frontend/v1/feed_pb";
import type { RosterColdGate } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import type { WorkspaceRef } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { drawFeedColdGate } from "../feed/asks/cold-gate.js";
import type { RowContext } from "../feed/cards/context.js";
import { clearDockHeight, DOCKED_CARD_CLASS, setDockHeight } from "../feed/gate-dock.js";
import { stopTicking } from "../feed/ticking.js";
import { createLogger } from "../log.js";
import type { PageSeen } from "../page-seen.js";
import type { AppContext, DaemonContext } from "../rpc/context.js";

const log = createLogger("webapp.host.gate");

/** The id of the webhost's gate element. */
export const WEBHOST_GATE_ID = "webhost-gate";

/** The root custom property the load button ends above: the gate's band, in pixels. */
export const GATE_BAND_PROPERTY = "--webhost-gate-band";

/** What the gate needs from its environment, injectable for tests. */
export interface WebhostGateEnv {
  readonly doc: Document;
  /** The element the gate is drawn in. */
  readonly el: HTMLElement;
  /** The webhost's own daemon context, which the card's answers go through. */
  readonly ctx: DaemonContext;
  /** An element's laid-out height; `getBoundingClientRect` when omitted. */
  readonly measure?: (el: Element) => number;
  /** Watch EL's size, calling FN on each change; a ResizeObserver when omitted. Answers the stop. */
  readonly watchSize?: (el: Element, fn: () => void) => () => void;
}

/** The webhost's gate. */
export interface WebhostGate {
  /** The roster's shown gates, whole. */
  setGates(gates: readonly RosterColdGate[]): void;
  /** The page now shown, or null for none. */
  setShown(id: string | null): void;
  /** The height every gate takes, PIXELS, border included: the composer's. */
  setHeight(pixels: number): void;
  /** Whether workspace ID's input window gave way to its gate: ADMITTED, or withdrawn as the window comes back. */
  setAdmitted(id: string, admitted: boolean): void;
  /** Stop, and draw nothing. */
  dispose(): void;
}

/** The gate drawn now: whose, which row, which card, and its element. */
interface Drawn {
  readonly workspace: string;
  readonly row: FeedId;
  readonly gate: FeedColdGate;
  readonly card: HTMLElement;
}

/** A page-seen that is always seen: the webhost's gate is drawn only on screen. */
const ALWAYS_SEEN: PageSeen = {
  isSeen: () => true,
  noteCurrent: () => undefined,
  onChange: () => () => undefined,
  dispose: () => undefined,
};

/**
 * The context a card drawn in the webhost answers through: the webhost's own
 * daemon context, addressed to WORKSPACE. The daemon context is the
 * prototype, so its live members (`client`, re-read per call) stay live.
 */
function gateContext(ctx: DaemonContext, workspace: WorkspaceRef): AppContext {
  return Object.create(ctx, {
    workspace: { value: workspace },
    seen: { value: ALWAYS_SEEN },
    composerEnabled: { value: false },
  }) as AppContext;
}

/** Create the webhost's gate over ENV. */
export function createWebhostGate(env: WebhostGateEnv): WebhostGate {
  const { doc, el } = env;
  const measure = env.measure ?? ((e: Element) => e.getBoundingClientRect().height);
  let gates = new Map<string, RosterColdGate>();
  let height: number | null = null;
  const admitted = new Set<string>();
  let shown: string | null = null;
  let drawn: Drawn | null = null;
  let band = -1;
  /** The shown workspace whose gate waits for Emacs, recorded once per wait. */
  let awaiting: string | null = null;

  el.id = WEBHOST_GATE_ID;
  el.setAttribute("data-component", "gate-dock");
  el.hidden = true;

  /** End the pages above the gate's band as laid out now. */
  const placeBand = (): void => {
    // THE EXACT HEIGHT, never rounded: a gate grown to fit a selection lays out
    // at a fractional height, and a rounded band left a seam between it and the
    // page above (measured in WebKit, 2026-10-29).
    const pixels = el.hidden ? 0 : measure(el);
    if (pixels === band) return;
    band = pixels;
    doc.documentElement.style.setProperty(GATE_BAND_PROPERTY, `${pixels}px`);
  };
  const stopWatch = (
    env.watchSize ??
    ((target: Element, fn: () => void) => {
      const watch = new ResizeObserver(fn);
      watch.observe(target);
      return () => watch.disconnect();
    })
  )(el, placeBand);

  /** Take the gate drawn now off screen. */
  const clear = (): void => {
    if (drawn === null) return;
    stopTicking(drawn.card);
    drawn.card.remove();
    drawn = null;
  };

  /** Draw the shown page's gate, keeping the card drawn while its row and facts are unchanged. */
  const render = (): void => {
    const wanted = shown === null ? undefined : gates.get(shown);
    // THE BAND STANDS ONLY WHILE ADMITTED. Emacs admits a workspace's gate
    // once that workspace's input window is off screen, and withdraws it
    // before the window is back (lisp/window.el), so a gate not
    // admitted stands where the input is still on screen: drawn now, the band
    // would double the composer.
    const slot = shown !== null && admitted.has(shown) ? height : null;
    const waiting = wanted !== undefined && slot === null ? shown : null;
    if (waiting !== awaiting && waiting !== null) {
      log.info("the shown workspace's gate stands, but Emacs has not hidden its composer for it; the band waits", {
        operation: "webhost.gate.awaiting-slot",
        context: { workspace: waiting },
      });
    }
    awaiting = waiting;
    if (
      wanted === undefined ||
      slot === null ||
      wanted.row === undefined ||
      wanted.gate === undefined ||
      wanted.workspace === undefined
    ) {
      if (drawn !== null) {
        log.info("the shown workspace's gate is gone; the webhost's gate band hides", {
          operation: "webhost.gate.hidden",
          context: { workspace: drawn.workspace },
        });
      }
      clear();
      el.hidden = true;
      clearDockHeight(el);
      placeBand();
      return;
    }
    const { row, gate, workspace } = wanted;
    if (
      drawn !== null &&
      drawn.workspace === workspace.id &&
      drawn.row.value === row.value &&
      equals(FeedColdGateSchema, drawn.gate, gate)
    ) {
      setDockHeight(el, slot);
      placeBand();
      return;
    }
    clear();
    const rc: RowContext = {
      ctx: gateContext(env.ctx, workspace),
      feed: "root",
      row: create(FeedRowSchema, { id: row, row: { case: "coldGate", value: gate } }),
      arrival: "push",
      revealRow: () => Promise.resolve(false),
    };
    const card = drawFeedColdGate(gate, rc);
    card.classList.add(DOCKED_CARD_CLASS);
    el.append(card);
    drawn = { workspace: workspace.id, row, gate, card };
    el.hidden = false;
    setDockHeight(el, slot);
    log.info("the shown workspace's gate stands; the chrome view draws it in the composer's slot", {
      operation: "webhost.gate.drawn",
      context: { workspace: workspace.id, row: row.value, slot },
    });
    // THE BAND IS PLACED NOW, in the same turn as the draw, so no frame shows
    // the page running under the gate before the size watch reports.
    placeBand();
  };

  return {
    setGates(next) {
      gates = new Map();
      for (const g of next) {
        if (g.workspace === undefined || g.row === undefined || g.gate === undefined) {
          log.error("the roster carried a cold gate missing its workspace, row or card; it is not drawn", {
            operation: "webhost.gate.malformed",
            context: { workspace: g.workspace?.id ?? null, row: g.row?.value ?? null, card: g.gate !== undefined },
          });
          continue;
        }
        gates.set(g.workspace.id, g);
      }
      render();
    },
    setShown(id) {
      shown = id;
      render();
    },
    setHeight(pixels) {
      height = pixels;
      render();
    },
    setAdmitted(id, isAdmitted) {
      if (isAdmitted) admitted.add(id);
      else admitted.delete(id);
      if (id === shown) render();
    },
    dispose() {
      stopWatch();
      clear();
      el.hidden = true;
    },
  };
}
