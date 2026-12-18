/**
 * text-scale — apply a daemon-owned text zoom to the DOM: THE ONE
 * IMPLEMENTATION every zoomed surface shares, so the feed's zoom and the
 * sidebar's glide, follow a pinch and settle exactly alike.
 *
 * A surface (`TextScaleSurface`) is one zoom: the feed's (feed/feed-text-scale.ts)
 * or the sidebar's (sidebar/sidebar-text-scale.ts). The daemon owns and
 * persists each as a single global scale and pushes it with its clamp range.
 * This module is the ONE place that lands such a value in the DOM: it writes
 * the surface's custom property (`--feed-text-scale`, `--sidebar-text-scale`)
 * on the document element, which every font size of the surface multiplies
 * into as `calc(<base> * var(<property>))` (see styles.css). The scale is
 * therefore applied in exactly one spot and reaches all of the surface's text
 * at once, while nothing outside the surface references the property.
 *
 * The FIRST value never waits for the push: the daemon serves the entry
 * document with every zoom in force already stamped onto the <html> element's
 * inline style (daemon/internal/server/assets.go), so the first paint is at
 * the saved zoom. The push then rewrites that same inline property, with every
 * later change.
 *
 * THE PAGE ON SCREEN RESCALES AT ONCE; A HIDDEN PAGE WHEN IT IS SHOWN. Every
 * open page hears the same push. A page Emacs shows applies the scale the
 * moment it arrives; one it does not show keeps the latest scale and applies
 * it the moment it is shown, so a change restyles no page nobody sees. (Each
 * page is a web view of its own, in a web content process of its own, so a
 * hidden page's restyle no longer shares a main thread with the shown page's,
 * and no page waits a turn behind the others.) A scale the page already shows
 * is not applied again: several watches may push the same value.
 *
 * A SCALE MOVES WHAT WAS DRAWN TO ITS WIDTHS, so whatever drew to them is
 * told (`onApplied`) in the same task the scale lands, and redraws in the same
 * layout.
 *
 * THE SCALE GLIDES on the page on screen (styles.css "THE TEXT ZOOMS
 * GLIDE"): the property is a transition, so between a landing and its end the
 * text is drawn at every size in between; whatever drew to the scale is told
 * again when the glide ends, to draw to the size it settled at.
 *
 * A TRACKPAD PINCH DRAWS THE SCALE LIVE (pinch-zoom.ts). While fingers move,
 * the page draws the scale they reach itself (`beginLive`), without the glide
 * (the surface's live attribute, which styles.css maps to no transition),
 * clamped to the range the daemon pushes with every scale (`setRange`). A push
 * that lands mid-pinch is kept, not drawn: the pinch owns what is drawn until
 * it ends and its own scale is set. A pinch whose set fails falls back to the
 * scale the daemon last pushed (`LiveScale.revert`).
 *
 * A PINCH COSTS ONE LAYOUT A FRAME, so it follows the fingers smoothly:
 *
 * - The scale is written once a frame, the latest the fingers reached, however
 *   many pinch events the frame carried (a trackpad sends several), so the
 *   surface is restyled and laid out at most once a frame.
 * - Whatever drew to the scale is told once, when the pinch ends, that the
 *   scale landed (`onApplied`), and re-measures then. A feed full of trees
 *   re-measuring per event was the pinch's stutter.
 * - Each frame that writes a new live scale tells only the live-frame
 *   listeners (`onLiveFrame`), which must draw without reading layout: a feed
 *   tree in view rewraps to the live scale (`liveScale`) from the widths it
 *   last measured, scaled (bubble/body.ts).
 */
import { createLogger } from "./log.js";
import type { Presence } from "./presence.js";
import { createListeners } from "./listeners.js";
import { oncePerFrame } from "./frame.js";

const log = createLogger("webapp.text-scale");

/** Which surface a zoom is, as its log operations name it. */
export type TextScaleSurfaceName = "feed" | "sidebar";

/** One zoomed surface: its name, the property its text multiplies into, and its live attribute. */
export interface TextScaleSurface {
  readonly name: TextScaleSurfaceName;
  /** The custom property every font size of the surface multiplies into. */
  readonly property: string;
  /** The attribute the document element wears while a pinch draws the surface's scale live. */
  readonly liveAttribute: string;
}

/** The operation every scale SURFACE's page lands is recorded under. */
export function textScaleApplied(surface: TextScaleSurfaceName): string {
  return `${surface}.text-scale.applied`;
}

/** What a page's scale needs: its surface, its document, whether it is shown, a clock, and frames. */
export interface TextScaleEnv {
  readonly surface: TextScaleSurface;
  readonly doc: Document;
  readonly presence: Pick<Presence, "shown" | "embedded" | "onChange">;
  /** A monotonic clock in ms, for how long a landing took. */
  readonly now: () => number;
  /** The frame a pinch's live scale is written at (frame.ts); a test runs it by hand. */
  readonly frame: (fn: () => void) => void;
}

/** The range the daemon clamps the scale to, pushed with every scale. */
export interface TextScaleRange {
  readonly min: number;
  readonly max: number;
}

/** One pinch's hold on the drawn scale (`TextScale.beginLive`). */
export interface LiveScale {
  /** The scale drawn when the pinch began. */
  readonly base: number;
  /** The scale the pinch reached: drawn now, or at the next frame. */
  current(): number;
  /** Draw SCALE at the next frame, clamped to the range; answers the scale it will draw. */
  draw(scale: number): number;
  /** The pinch is over: draws the scale it settled at now, tells the listeners once, and answers it. */
  end(): number;
  /** The settled scale could not be set: draw the scale the daemon last pushed. */
  revert(): void;
}

/** A page's text scale for one surface. */
export interface TextScale {
  /** Take SCALE, pushed by a feed watch. */
  apply(scale: number): void;
  /** Take the daemon's clamp range, pushed with every scale. */
  setRange(range: TextScaleRange): void;
  /** Hold the drawn scale for a pinch, or null while no range is known yet or one is already held. */
  beginLive(): LiveScale | null;
  /** Tell LISTENER each time a scale lands, after it lands; answers the unsubscribe. */
  onApplied(listener: () => void): () => void;
  /** The scale a pinch draws now, or null while no pinch holds the scale. */
  liveScale(): number | null;
  /** Tell LISTENER each frame a pinch writes a new live scale, after it is written; answers the unsubscribe. */
  onLiveFrame(listener: () => void): () => void;
}

/** The page's scale over ENV. */
export function createTextScale(env: TextScaleEnv): TextScale {
  const { surface, doc, presence, now, frame } = env;
  const { property, liveAttribute } = surface;
  const listeners = createListeners<[]>();
  const liveListeners = createListeners<[]>();
  const shownValue = (): string => doc.documentElement.style.getPropertyValue(property);
  let pending: number | null = null;
  let range: TextScaleRange | null = null;
  // The scale the daemon last pushed, which a failed pinch falls back to.
  let pushed: number | null = null;
  let live: LiveScale | null = null;
  // The scale a pinch has written onto the page, while one holds it.
  let liveWritten: number | null = null;

  /** Land SCALE now, and record how long the page took to take it. */
  const land = (scale: number, when: "shown" | "on-show"): void => {
    if (shownValue() === String(scale)) return;
    const started = now();
    doc.documentElement.style.setProperty(property, String(scale));
    listeners.notify();
    // The layout the scale costs, taken here so it is paid in this task and
    // measured.
    void doc.documentElement.offsetHeight;
    log.info("applied the {surface} text scale", {
      operation: textScaleApplied(surface.name),
      context: { scale, when, restyle_ms: Math.round(now() - started) },
    }, { surface: surface.name });
  };

  doc.documentElement.addEventListener("transitionend", (event) => {
    if (event.propertyName !== property) return;
    listeners.notify();
    log.debug("the {surface} text zoom finished gliding", {
      operation: `${surface.name}.text-scale.settled`,
      context: { scale: shownValue() },
    }, { surface: surface.name });
  });

  presence.onChange(() => {
    if (pending === null || !presence.shown()) return;
    const scale = pending;
    pending = null;
    land(scale, "on-show");
  });

  /**
   * The scale the page draws or glides to, as a number. A page that knows the
   * range has had a push land, on top of the scale the daemon stamped into the
   * served page, so a value that reads as no scale is a defect in the page.
   */
  const drawnTarget = (): number => {
    const value = Number.parseFloat(shownValue());
    if (!Number.isFinite(value) || value <= 0) {
      log.error("a pinch began on a page whose {surface} text scale reads as no number", {
        operation: `${surface.name}.text-scale.live-unreadable`,
        context: { shown: shownValue() },
      }, { surface: surface.name });
      throw new Error("feed text scale: the page's scale reads as no number");
    }
    return value;
  };

  /** Hold the drawn scale for one pinch over RANGE_NOW. */
  const holdLive = (rangeNow: TextScaleRange): LiveScale => {
    const base = drawnTarget();
    // The scale the fingers reached, which the next frame writes.
    let drawn = base;
    let over = false;
    const write = (): void => {
      if (shownValue() !== String(drawn)) doc.documentElement.style.setProperty(property, String(drawn));
    };
    // A hold that ended before its frame has drawn what it settled at.
    const writeAtFrame = oncePerFrame(frame, () => {
      if (over || shownValue() === String(drawn)) return;
      write();
      liveWritten = drawn;
      liveListeners.notify();
    });
    doc.documentElement.setAttribute(liveAttribute, "");
    liveWritten = base;
    const release = (): void => {
      if (over) {
        log.error("a pinch's hold on the {surface} text scale was released twice", {
          operation: `${surface.name}.text-scale.live-unbalanced`,
          context: { base, drawn },
        }, { surface: surface.name });
        throw new Error("feed text scale: a live hold was released twice");
      }
      over = true;
      live = null;
      liveWritten = null;
      doc.documentElement.removeAttribute(liveAttribute);
    };
    return {
      base,
      current: () => drawn,
      draw(scale) {
        if (over) {
          log.error("a pinch drew the {surface} text scale after its hold ended", {
            operation: `${surface.name}.text-scale.live-ended`,
            context: { scale: String(scale) },
          }, { surface: surface.name });
          throw new Error("feed text scale: drew after the live hold ended");
        }
        drawn = clampScale(scale, rangeNow);
        writeAtFrame();
        return drawn;
      },
      end() {
        release();
        write();
        // The trees kept their wrap while the fingers moved; they wrap to the
        // settled scale now, once.
        if (drawn !== base) listeners.notify();
        return drawn;
      },
      revert() {
        if (!over) release();
        if (pushed === null) return;
        // The page may already draw the pushed scale while the trees still
        // wear the wrap of the scale the pinch began at.
        if (shownValue() === String(pushed) && pushed !== base) listeners.notify();
        else land(pushed, "shown");
      },
    };
  };

  return {
    apply(scale) {
      if (!Number.isFinite(scale) || scale <= 0) {
        log.warn("ignored a non-finite or non-positive {surface} text scale", {
          operation: `${surface.name}.text-scale.invalid`,
          context: { scale: String(scale) },
        }, { surface: surface.name });
        return;
      }
      pushed = scale;
      if (live !== null) {
        log.debug("kept a {surface} text scale pushed mid-pinch; the pinch's own scale is set when it ends", {
          operation: `${surface.name}.text-scale.kept-mid-pinch`,
          context: { scale },
        }, { surface: surface.name });
        return;
      }
      if (!presence.embedded || presence.shown()) {
        pending = null;
        land(scale, "shown");
        return;
      }
      // A HIDDEN PAGE KEEPS THE LATEST SCALE until it is shown; one it
      // already shows needs nothing.
      pending = shownValue() === String(scale) ? null : scale;
    },
    setRange(next) {
      if (!Number.isFinite(next.min) || !Number.isFinite(next.max) || next.min <= 0 || next.max < next.min) {
        log.error("the daemon pushed a {surface} text scale range that is no range", {
          operation: `${surface.name}.text-scale.range-invalid`,
          context: { min: String(next.min), max: String(next.max) },
        }, { surface: surface.name });
        throw new Error(`feed text scale: [${next.min}, ${next.max}] is no range`);
      }
      range = next;
    },
    beginLive() {
      if (range === null) {
        log.debug("a pinch began before the daemon pushed the {surface} scale's range; it draws nothing", {
          operation: `${surface.name}.text-scale.live-no-range`,
          context: {},
        }, { surface: surface.name });
        return null;
      }
      if (live !== null) return null;
      pending = null;
      live = holdLive(range);
      return live;
    },
    onApplied(listener) {
      return listeners.add(listener);
    },
    liveScale() {
      return liveWritten;
    },
    onLiveFrame(listener) {
      return liveListeners.add(listener);
    },
  };
}

/** SCALE held inside RANGE, to the thousandth, so the set value reads tidily. */
export function clampScale(scale: number, range: TextScaleRange): number {
  const rounded = Math.round(scale * 1000) / 1000;
  return Math.min(range.max, Math.max(range.min, rounded));
}

/** A push of SURFACE's zoom: the scale with the range the daemon clamps to. */
export interface TextScalePush {
  readonly scale: number;
  readonly minScale: number;
  readonly maxScale: number;
}

/** Take PUSH onto SCALE: its range, then its scale. */
export function applyTextScalePush(scale: TextScale, push: TextScalePush): void {
  scale.setRange({ min: push.minScale, max: push.maxScale });
  scale.apply(push.scale);
}
