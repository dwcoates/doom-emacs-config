/**
 * pinch-zoom — THE TRACKPAD PINCH ZOOMS THE FEED TEXT, smoothly, on macOS and
 * Linux alike.
 *
 * The feed text zoom is the daemon's (feed-text-scale.ts): `C-+`/`C--` in
 * Emacs nudge it a step at a time. A pinch over the feed zooms the same scale,
 * continuously: the page draws every scale the fingers pass through on its own
 * (`FeedTextScale.beginLive`, at once and without the glide), and when the
 * pinch ends it sets the scale it settled at (agentrepl.v1.SetFeedTextScale),
 * which the daemon clamps, persists and pushes to every other page.
 *
 * THE PINCH ARRIVES IN ONE OF TWO SHAPES, and both are taken:
 *
 * - WebKit on macOS (the WKWebView Emacs's xwidget holds) sends GestureEvents:
 *   `gesturestart`, a `gesturechange` per frame whose `scale` is the fingers'
 *   spread relative to where they began, and `gestureend`.
 * - WebKitGTK on Linux, and Chromium and Firefox anywhere, send a `wheel` with
 *   `ctrlKey` set whose `deltaY` is the step (`-100 * ln(factor)`, Chromium's
 *   convention, so `exp(-deltaY / 100)` is the factor). Such a stream has no
 *   end event, so it ends once the wheel goes quiet (wheel-quiet.ts). A
 *   `ctrl`+mouse wheel arrives the same way, and each notch is capped at
 *   `PINCH_WHEEL_STEP_CAP_PX` so it moves the scale a step, not a leap.
 *
 * Both are `preventDefault`ed, so the platform's own zoom (WebKitGTK's page
 * magnification, a browser's page zoom) never runs over the feed. A WebKit
 * that sends both shapes for one pinch is drawn once: a `ctrl`+wheel during a
 * gesture is taken by the gesture.
 *
 * THE VIEW STAYS WHERE THE READER IS. A zoom resizes every row, and the feed's
 * own scroll anchoring (scroll.ts `TailFollow`, the `prependCompensation`
 * cause) already holds the first row the reader sees at its place, or holds
 * the tail when the view stands there; the pinch moves nothing of its own.
 *
 * A SET THAT FAILS draws the scale the daemon last pushed again
 * (`LiveScale.revert`), so the page never shows a scale the daemon does not
 * hold; the failure is recorded by `callUnary` and filed on the chip
 * (`reportedUnary`).
 */
import { create } from "@bufbuild/protobuf";
import {
  SetFeedTextScaleRequestSchema,
  SetFeedTextScaleResponseSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_feed_text_scale_pb";
import { createLogger } from "../log.js";
import { nextFrame } from "../frame.js";
import { reportedUnary } from "../rpc/control-call.js";
import type { AppContext } from "../rpc/context.js";
import { wheelDeltaPx } from "../scroll.js";
import { createWheelQuiet, type WheelQuietStats } from "../wheel-quiet.js";
import { pageFeedTextScale, type FeedTextScale, type LiveScale } from "./feed-text-scale.js";

const log = createLogger("webapp.feed.pinch-zoom");

/** The operation a pinch that set a new scale is recorded under. */
export const PINCH_ZOOM_SET = "feed.pinch-zoom.set";

/**
 * How far one `ctrl`+wheel event may move the scale, in its pixel delta: a
 * trackpad pinch's per-frame delta is a few pixels, while a mouse wheel's notch
 * is a hundred or more, which uncapped would be a factor of e per notch. At 10
 * a notch moves the scale by about ten percent.
 */
export const PINCH_WHEEL_STEP_CAP_PX = 10;

/** The pixel delta that moves the scale by a factor of e (Chromium's pinch convention). */
const PINCH_WHEEL_PX_PER_E = 100;

/** WebKit's GestureEvent, which the DOM's types do not declare. */
interface GestureEvent extends Event {
  readonly scale: number;
}

/** What one pinch input is. */
type PinchInput = "gesture" | "wheel";

/** What the pinch needs: the box it is caught on, the page's scale, and the set. */
export interface PinchZoomEnv {
  /** The feed's scroll box: a pinch anywhere over the feed. */
  readonly box: HTMLElement;
  /** The page's scale, which the pinch draws live. */
  readonly scale: Pick<FeedTextScale, "beginLive">;
  /** Set the scale the pinch settled at; answers whether the daemon took it. */
  readonly set: (scale: number) => Promise<boolean>;
  /** The frame seam a test runs by hand. */
  readonly frame?: (fn: () => void) => void;
}

/** Catch the pinch over ENV's box; answers the uninstall. */
export function installPinchZoom(env: PinchZoomEnv): () => void {
  const { box, scale, set } = env;
  let hold: LiveScale | null = null;
  let input: PinchInput | null = null;
  let events = 0;

  /** The pinch is over: set the scale it settled at. */
  const finish = (how: PinchInput, stats: WheelQuietStats | null): void => {
    const held = hold;
    if (held === null) return;
    hold = null;
    input = null;
    const settled = held.end();
    const context = {
      input: how,
      from: held.base,
      to: settled,
      events,
      ...(stats === null ? {} : { quiet_frames_waited: stats.framesWaited, longest_gap_frames: stats.longestGapFrames }),
    };
    if (settled === held.base) {
      log.debug("a pinch ended where it began; nothing is set", { operation: "feed.pinch-zoom.unchanged", context });
      return;
    }
    log.info("a pinch zoomed the feed text", { operation: PINCH_ZOOM_SET, context });
    void set(settled).then((took) => {
      if (took) return;
      log.info("the pinch's scale was not set; the feed draws the daemon's scale again", {
        operation: "feed.pinch-zoom.reverted",
        context,
      });
      held.revert();
    });
  };

  const quiet = createWheelQuiet((stats) => finish("wheel", stats), env.frame ?? nextFrame);

  /** Begin a pinch by INPUT, unless one is under way; answers whether one is held. */
  const begin = (by: PinchInput): boolean => {
    if (hold !== null) return true;
    hold = scale.beginLive();
    if (hold === null) return false;
    input = by;
    events = 0;
    return true;
  };

  let gestureBase = 0;
  const onGestureStart = (event: Event): void => {
    event.preventDefault();
    // A ctrl+wheel stream WebKit began for this same pinch hands it over.
    if (input === "wheel") quiet.cancel();
    if (!begin("gesture") || hold === null) return;
    input = "gesture";
    gestureBase = hold.current();
  };
  const onGestureChange = (event: Event): void => {
    event.preventDefault();
    if (input !== "gesture" || hold === null) return;
    events += 1;
    hold.draw(gestureBase * (event as GestureEvent).scale);
  };
  const onGestureEnd = (event: Event): void => {
    event.preventDefault();
    if (input !== "gesture") return;
    finish("gesture", null);
  };
  const onWheel = (event: WheelEvent): void => {
    if (!event.ctrlKey) return;
    event.preventDefault();
    if (input === "gesture") return;
    const fresh = hold === null;
    if (!begin("wheel") || hold === null) return;
    events += 1;
    // The wheel that begins the stream is where the quiet count starts, so
    // it breaks no frame of it; every later one does.
    if (fresh) {
      quiet.forget();
      quiet.start();
    } else {
      quiet.wheeled();
    }
    const px = wheelDeltaPx(event, box.clientHeight);
    const step = Math.max(-PINCH_WHEEL_STEP_CAP_PX, Math.min(PINCH_WHEEL_STEP_CAP_PX, px));
    hold.draw(hold.current() * Math.exp(-step / PINCH_WHEEL_PX_PER_E));
  };

  box.addEventListener("gesturestart", onGestureStart);
  box.addEventListener("gesturechange", onGestureChange);
  box.addEventListener("gestureend", onGestureEnd);
  box.addEventListener("wheel", onWheel, { passive: false });
  return () => {
    box.removeEventListener("gesturestart", onGestureStart);
    box.removeEventListener("gesturechange", onGestureChange);
    box.removeEventListener("gestureend", onGestureEnd);
    box.removeEventListener("wheel", onWheel);
    quiet.cancel();
    // A feed going away mid-pinch sets nothing: the page draws the daemon's
    // scale again, as it would after a set that failed.
    const held = hold;
    if (held === null) return;
    hold = null;
    input = null;
    held.revert();
    log.info("the feed went away mid-pinch; its scale is not set", {
      operation: "feed.pinch-zoom.abandoned",
      context: { from: held.base, events },
    });
  };
}

/** Set the feed text zoom to SCALE; answers whether the daemon took it (`reportedUnary` files a failure). */
export async function setFeedTextScale(ctx: AppContext, scale: number): Promise<boolean> {
  const response = await reportedUnary(
    ctx,
    "zoom the feed text",
    "SetFeedTextScale",
    (client) => client.setFeedTextScale(create(SetFeedTextScaleRequestSchema, { scale })),
    SetFeedTextScaleResponseSchema,
  );
  return response !== undefined;
}

/** Catch the pinch over the page's feed BOX, drawing the page's own scale and setting it through CTX. */
export function installFeedPinchZoom(ctx: AppContext, box: HTMLElement): () => void {
  return installPinchZoom({
    box,
    scale: pageFeedTextScale(box.ownerDocument),
    set: (scale) => setFeedTextScale(ctx, scale),
  });
}
