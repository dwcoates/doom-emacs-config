/**
 * interaction-report — THE READER'S OWN HAND ON THE FEED IS THEIR INTERACTION
 * WITH THE WORKSPACE (owner request, 2026-11-23).
 *
 * A workspace is viewed exactly when the user has interacted with it since its
 * status last changed, and the editor's recency walk orders workspaces by when
 * the user last did (agentrepl.v1.ReportUserInteraction). Scrolling the feed is
 * one of those interactions, and only the page sees it, so the page reports it.
 *
 * ONLY THE READER'S OWN INPUT COUNTS. The report rides the very events the
 * feed's scroll owner reads as the reader's input (`READER_INPUTS`: a wheel, a
 * touch, a grab of the scroll bar, a key while the feed has focus), which
 * precede the movement they cause. A scroll the page makes itself (following
 * new output, revealing a row, a jump) raises none of them, so it is never
 * reported.
 *
 * A FULL PAGE OF SCROLLING IS WHAT COUNTS (owner request, 2026-12-15). Any
 * movement used to mark the workspace viewed, which a brush of the wheel did.
 * Now the distance the feed moves while the reader drives it is summed
 * (`scrolledPx`), and the report goes out once the sum reaches one page of the
 * feed (the scroll box's own height). The reader drives the feed from the
 * moment of their input until `READER_SCROLL_WINDOW_MS` after it (a wheel's
 * momentum tail), or for as long as a pointer they pressed stays down (a drag
 * of the scroll bar). Movement outside that is the page's own and adds
 * nothing.
 *
 * A GESTURE IS ONE REPORT. One report is in flight at a time, and an input
 * within `INTERACTION_REPORT_SPACING_MS` of the last report sent is the same
 * gesture, so it is dropped rather than held. The spacing is a rate limit, not
 * a bound on anything: the daemon re-stamps and publishes nothing for a repeat
 * that changes nothing a client draws, so a dropped repeat loses nothing.
 *
 * A REFUSAL IS RECORDED and changes nothing here: the reader's next gesture
 * reports again. A transport failure is recorded by `callUnary`.
 *
 * A HANDOVER ARM IS RECORDED AT INFO, never as a refusal. While a handover
 * moves the workspace, a report can reach a daemon that does not serve it yet
 * (`not_yet_adopted`): that is the handover's lifecycle state, which the page
 * draws on its own (sidebar/handover.ts, `standsAsHandover`), and the
 * reader's next gesture reports again to whichever daemon serves it then. A
 * workspace page's `transferring_away` is no quiet state but its terminal
 * "this workspace moved" notice (rpc/moved.ts), so it stays a refusal.
 */
import { create } from "@bufbuild/protobuf";
import {
  ReportUserInteractionRequestSchema,
  ReportUserInteractionResponseSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_report_user_interaction_pb";
import { createLogger } from "../log.js";
import type { AppContext } from "../rpc/context.js";
import { callUnary } from "../rpc/unary.js";
import { READER_INPUTS } from "../scroll.js";
import { standsAsHandover } from "../sidebar/handover.js";

const log = createLogger("webapp.feed.interaction-report");

/**
 * How long after a report the reader's further input is the same gesture: a
 * wheel or trackpad stream, its momentum tail included, lasts about a second
 * (scroll.ts's quiet-frame count reads the same stream), so two seconds holds
 * one gesture and lets the next one report.
 */
export const INTERACTION_REPORT_SPACING_MS = 2000;

/**
 * How long after the reader's last input the feed's movement is still theirs:
 * a wheel or trackpad stream's momentum tail lasts about a second
 * (scroll.ts's quiet-frame count reads the same stream), so two seconds holds
 * the tail and no more.
 */
export const READER_SCROLL_WINDOW_MS = 2000;

/** The slice of the page the reporter needs. */
export type InteractionReportContext = Pick<AppContext, "client" | "clientAt" | "failures" | "isQuiesced" | "isAdopting" | "awaitAdopted" | "workspace" | "ticker">;

/**
 * Report the reader's input on BOX, the workspace's feed scroll box, as their
 * interaction with CTX's workspace. Returns the uninstaller.
 */
export function installFeedInteractionReport(ctx: InteractionReportContext, box: HTMLElement): () => void {
  let inFlight = false;
  let lastSentMs: number | null = null;
  // The distance the reader has scrolled the feed since the last report was
  // attempted, the box's scroll position as of the last scroll event, when
  // the reader last gave input, and whether a pointer they pressed is down.
  let scrolledPx = 0;
  let lastTop = box.scrollTop;
  let lastInputMs: number | null = null;
  let lastInputKind = "";
  let pointerDown = false;

  const report = async (kind: string): Promise<void> => {
    try {
      const response = await callUnary(
        ctx,
        "ReportUserInteraction",
        (client) =>
          client.reportUserInteraction(
            create(ReportUserInteractionRequestSchema, {
              workspace: ctx.workspace,
              interaction: { kind: { case: "feedScrolled", value: {} } },
            }),
          ),
        ReportUserInteractionResponseSchema,
      );
      const result = response.result;
      if (result.case === "success") {
        log.debug("told the daemon the reader scrolled the feed", {
          operation: "feed.interaction-reported",
          context: { input: kind },
        });
        return;
      }
      const arm = result.case === "error" ? result.value.cause.case : undefined;
      if (arm !== undefined && standsAsHandover(arm, ctx)) {
        log.info("the reader's interaction waits on a handover: no daemon serves the workspace yet; the next gesture reports again", {
          operation: "feed.interaction-handover",
          context: { input: kind, arm },
        });
        return;
      }
      log.error("the daemon refused the reader's interaction: {refusal}", {
        operation: "feed.interaction-refused",
        context: { input: kind },
      }, { refusal: String(arm) });
    } catch (err) {
      // callUnary owns the failure's record; this notes that the next
      // gesture reports again.
      log.info("the reader's interaction did not reach the daemon; the next gesture reports again: {err}", {
        operation: "feed.interaction-unsent",
        context: { input: kind },
      }, { err: String(err) });
    } finally {
      inFlight = false;
    }
  };

  const send = (kind: string): void => {
    const now = ctx.ticker.now();
    if (inFlight) return;
    if (lastSentMs !== null && now - lastSentMs < INTERACTION_REPORT_SPACING_MS) return;
    inFlight = true;
    lastSentMs = now;
    void report(kind);
  };

  const onInput = (event: Event): void => {
    lastInputMs = ctx.ticker.now();
    lastInputKind = event.type;
    if (event.type === "pointerdown") pointerDown = true;
  };

  const onPointerEnd = (): void => {
    pointerDown = false;
  };

  const onScroll = (): void => {
    const moved = Math.abs(box.scrollTop - lastTop);
    lastTop = box.scrollTop;
    const readerDriving = pointerDown || (lastInputMs !== null && ctx.ticker.now() - lastInputMs <= READER_SCROLL_WINDOW_MS);
    if (!readerDriving) return;
    scrolledPx += moved;
    if (scrolledPx < box.clientHeight) return;
    scrolledPx = 0;
    send(lastInputKind);
  };

  for (const kind of READER_INPUTS) {
    box.addEventListener(kind, onInput, { passive: true, capture: true });
  }
  box.addEventListener("scroll", onScroll, { passive: true });
  // A drag of the scroll bar ends wherever the pointer is released, which
  // need not be over the box.
  window.addEventListener("pointerup", onPointerEnd, true);
  window.addEventListener("pointercancel", onPointerEnd, true);
  return () => {
    box.removeEventListener("scroll", onScroll);
    window.removeEventListener("pointerup", onPointerEnd, true);
    window.removeEventListener("pointercancel", onPointerEnd, true);
    for (const kind of READER_INPUTS) {
      box.removeEventListener(kind, onInput, { capture: true });
    }
  };
}
