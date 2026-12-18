/**
 * pinch-zoom — THE TRACKPAD PINCH ZOOMS A SURFACE'S TEXT, smoothly, on macOS
 * and Linux alike: THE ONE IMPLEMENTATION the feed (feed/pinch-zoom.ts) and
 * the sidebar (sidebar/pinch-zoom.ts) share, so a pinch over either feels the
 * same: the same per-frame drawing, the same step per wheel notch, the same
 * end, the same clamp.
 *
 * A surface's zoom is the daemon's (text-scale.ts). A pinch over the surface
 * zooms it continuously: the page draws the scale the fingers reach on its own
 * (`TextScale.beginLive`, once a frame and without the glide), and when the
 * pinch ends it sets the scale it settled at (the surface's own set,
 * agentrepl.v1.SetFeedTextScale or agentrepl.v1.SetSidebarTextScale), which
 * the daemon clamps, persists and pushes to every other page.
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
 * magnification, a browser's page zoom) never runs over the surface. A WebKit
 * that sends both shapes for one pinch is drawn once: a `ctrl`+wheel during a
 * gesture is taken by the gesture.
 *
 * THE VIEW STAYS WHERE THE READER IS. A zoom resizes every row, and the
 * surface's own scroll anchoring holds what the reader sees (the feed's
 * scroll.ts `TailFollow`, the browser's own scroll anchoring in the sidebar);
 * the pinch moves nothing of its own.
 *
 * A SET THAT FAILS draws the scale the daemon last pushed again
 * (`LiveScale.revert`), so the page never shows a scale the daemon does not
 * hold; the failure is recorded by `callUnary` and filed on the chip
 * (`reportedUnary`).
 */
import { createLogger } from "./log.js";
import { nextFrame } from "./frame.js";
import { wheelDeltaPx } from "./scroll.js";
import { createWheelQuiet, type WheelQuietStats } from "./wheel-quiet.js";
import type { LiveScale, TextScale, TextScaleSurfaceName } from "./text-scale.js";

const log = createLogger("webapp.pinch-zoom");

/** The operation a pinch over SURFACE that set a new scale is recorded under. */
export function pinchZoomSet(surface: TextScaleSurfaceName): string {
  return `${surface}.pinch-zoom.set`;
}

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

/** What the pinch needs: its surface, the box it is caught on, the page's scale, and the set. */
export interface PinchZoomEnv {
  /** The surface the pinch zooms, as its log operations name it. */
  readonly surface: TextScaleSurfaceName;
  /** The surface's box: a pinch anywhere over it. */
  readonly box: HTMLElement;
  /** The page's scale for the surface, which the pinch draws live. */
  readonly scale: Pick<TextScale, "beginLive">;
  /** Set the scale the pinch settled at; answers whether the daemon took it. */
  readonly set: (scale: number) => Promise<boolean>;
  /** The frame seam a test runs by hand. */
  readonly frame?: (fn: () => void) => void;
}

/** Catch the pinch over ENV's box; answers the uninstall. */
export function installPinchZoom(env: PinchZoomEnv): () => void {
  const { surface, box, scale, set } = env;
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
      log.debug("a pinch ended where it began; nothing is set", { operation: `${surface}.pinch-zoom.unchanged`, context });
      return;
    }
    log.info("a pinch zoomed the {surface} text", { operation: pinchZoomSet(surface), context }, { surface });
    void set(settled).then((took) => {
      if (took) return;
      log.info("the pinch's scale was not set; the {surface} draws the daemon's scale again", {
        operation: `${surface}.pinch-zoom.reverted`,
        context,
      }, { surface });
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
    // A surface going away mid-pinch sets nothing: the page draws the
    // daemon's scale again, as it would after a set that failed.
    const held = hold;
    if (held === null) return;
    hold = null;
    input = null;
    held.revert();
    log.info("the {surface} went away mid-pinch; its scale is not set", {
      operation: `${surface}.pinch-zoom.abandoned`,
      context: { from: held.base, events },
    }, { surface });
  };
}
