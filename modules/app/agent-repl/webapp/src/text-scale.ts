/**
 * feed-text-scale — apply the daemon-owned feed text zoom to the DOM.
 *
 * The daemon owns and persists a single global feed text scale and pushes it on
 * every feed watch (frontend.v1.FeedTextScale). This module is the ONE place
 * that lands that value in the DOM: it writes the `--feed-text-scale` custom
 * property on the document element, which every feed-scroll font-size multiplies
 * into as `calc(<base> * var(--feed-text-scale))` (see styles.css). The scale is
 * therefore applied in exactly one spot and reaches all feed text at once, while
 * nothing outside the feed references the property.
 *
 * The FIRST value never waits for the watch: the daemon serves the entry
 * document with the zoom in force already stamped onto the <html> element's
 * inline `--feed-text-scale` (daemon/internal/server/assets.go), so the first
 * paint is at the saved zoom. The watch's push then rewrites that same inline
 * property, with every later change.
 *
 * THE PAGE ON SCREEN RESCALES AT ONCE; A HIDDEN PAGE WHEN IT IS SHOWN. Every
 * open workspace's page hears the same push. A page Emacs shows applies the
 * scale the moment it arrives; one it does not show keeps the latest scale and
 * applies it the moment it is shown, so a nudge restyles no page nobody sees.
 * (Each page is a web view of its own, in a web content process of its own,
 * so a hidden page's restyle no longer shares a main thread with the shown
 * page's, and no page waits a turn behind the others.) A scale the page
 * already shows is not applied again: the root feed and every sub-feed watch
 * push the same value.
 *
 * A SCALE MOVES EVERY TREE'S DRAWN WIDTHS, so whatever drew to them is told
 * (`onFeedTextScaleApplied`) in the same task the scale lands, and redraws in
 * the same layout.
 *
 * THE SCALE GLIDES on the page on screen (styles.css "THE FEED TEXT ZOOM
 * GLIDES"): the property is a transition, so between a landing and its end the
 * text is drawn at every size in between. A tree is measured at the WIDER of
 * the size drawn now and the size it is gliding to
 * (`feedTextScaleToMeasure`), so no line it wraps is ever wider than the
 * budget while the glide runs; and whatever drew to the scale is told again
 * when the glide ends, to wrap to the size it settled at.
 *
 * A TRACKPAD PINCH DRAWS THE SCALE LIVE (feed/pinch-zoom.ts). While fingers
 * move, the page draws the scale they reach itself (`beginLive`), without the
 * glide (`FEED_TEXT_LIVE_ATTRIBUTE`, which styles.css maps to no transition),
 * clamped to the range the daemon pushes with every scale (`setRange`). A push
 * that lands mid-pinch is kept, not drawn: the pinch owns what is drawn until
 * it ends and its own scale is set. A pinch whose set fails falls back to the
 * scale the daemon last pushed (`LiveScale.revert`).
 *
 * A PINCH COSTS ONE LAYOUT A FRAME, so it follows the fingers smoothly:
 *
 * - The scale is written once a frame, the latest the fingers reached, however
 *   many pinch events the frame carried (a trackpad sends several), so the
 *   feed is restyled and laid out at most once a frame.
 * - Whatever drew to the scale is told once, when the pinch ends, that the
 *   scale landed (`onFeedTextScaleApplied`), and re-measures then. Every tree
 *   re-measuring its pieces is a forced layout of its own, and a feed full of
 *   trees doing that per event was the pinch's stutter.
 * - Each frame that writes a new live scale tells only the live-frame
 *   listeners (`onFeedTextScaleLiveFrame`), which must draw without reading
 *   layout: a tree in view rewraps to the live scale (`feedTextLiveScale`)
 *   from the widths it last measured, scaled, so its rails and continuation
 *   lines stay whole while the fingers move (bubble/body.ts).
 */
import { createLogger } from "../log.js";
import { perDocument } from "../per-document.js";
import { pagePresence, type Presence } from "../presence.js";
import { createListeners } from "../listeners.js";
import { nextFrame, oncePerFrame } from "../frame.js";

const log = createLogger("webapp.feed.feed-text-scale");

/** The custom property every feed font-size multiplies into. */
export const FEED_TEXT_SCALE_PROPERTY = "--feed-text-scale";

/** The attribute the document element wears while a pinch draws the scale live. */
export const FEED_TEXT_LIVE_ATTRIBUTE = "data-feed-text-live";

/** The operation every scale this page lands is recorded under. */
export const FEED_TEXT_SCALE_APPLIED = "feed.text-scale.applied";

/** What a page's scale needs: its document, whether it is shown, a clock, and frames. */
export interface FeedTextScaleEnv {
  readonly doc: Document;
  readonly presence: Pick<Presence, "shown" | "embedded" | "onChange">;
  /** A monotonic clock in ms, for how long a landing took. */
  readonly now: () => number;
  /** The frame a pinch's live scale is written at (frame.ts); a test runs it by hand. */
  readonly frame: (fn: () => void) => void;
}

/** The range the daemon clamps the scale to, pushed with every scale. */
export interface FeedTextScaleRange {
  readonly min: number;
  readonly max: number;
}

/** One pinch's hold on the drawn scale (`FeedTextScale.beginLive`). */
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

/** A page's feed text scale. */
export interface FeedTextScale {
  /** Take SCALE, pushed by a feed watch. */
  apply(scale: number): void;
  /** Take the daemon's clamp range, pushed with every scale. */
  setRange(range: FeedTextScaleRange): void;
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
export function createFeedTextScale(env: FeedTextScaleEnv): FeedTextScale {
  const { doc, presence, now, frame } = env;
  const listeners = createListeners<[]>();
  const liveListeners = createListeners<[]>();
  const shownValue = (): string => doc.documentElement.style.getPropertyValue(FEED_TEXT_SCALE_PROPERTY);
  let pending: number | null = null;
  let range: FeedTextScaleRange | null = null;
  // The scale the daemon last pushed, which a failed pinch falls back to.
  let pushed: number | null = null;
  let live: LiveScale | null = null;
  // The scale a pinch has written onto the page, while one holds it.
  let liveWritten: number | null = null;

  /** Land SCALE now, and record how long the page took to take it. */
  const land = (scale: number, when: "shown" | "on-show"): void => {
    if (shownValue() === String(scale)) return;
    const started = now();
    doc.documentElement.style.setProperty(FEED_TEXT_SCALE_PROPERTY, String(scale));
    listeners.notify();
    // The layout the scale costs, taken here so it is paid in this task and
    // measured.
    void doc.documentElement.offsetHeight;
    log.info("applied the feed text scale", {
      operation: FEED_TEXT_SCALE_APPLIED,
      context: { scale, when, restyle_ms: Math.round(now() - started) },
    });
  };

  doc.documentElement.addEventListener("transitionend", (event) => {
    if (event.propertyName !== FEED_TEXT_SCALE_PROPERTY) return;
    listeners.notify();
    log.debug("the feed text zoom finished gliding", {
      operation: "feed.text-scale.settled",
      context: { scale: shownValue() },
    });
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
      log.error("a pinch began on a page whose feed text scale reads as no number", {
        operation: "feed.text-scale.live-unreadable",
        context: { shown: shownValue() },
      });
      throw new Error("feed text scale: the page's scale reads as no number");
    }
    return value;
  };

  /** Hold the drawn scale for one pinch over RANGE_NOW. */
  const holdLive = (rangeNow: FeedTextScaleRange): LiveScale => {
    const base = drawnTarget();
    // The scale the fingers reached, which the next frame writes.
    let drawn = base;
    let over = false;
    const write = (): void => {
      if (shownValue() !== String(drawn)) doc.documentElement.style.setProperty(FEED_TEXT_SCALE_PROPERTY, String(drawn));
    };
    // A hold that ended before its frame has drawn what it settled at.
    const writeAtFrame = oncePerFrame(frame, () => {
      if (over || shownValue() === String(drawn)) return;
      write();
      liveWritten = drawn;
      liveListeners.notify();
    });
    doc.documentElement.setAttribute(FEED_TEXT_LIVE_ATTRIBUTE, "");
    liveWritten = base;
    const release = (): void => {
      if (over) {
        log.error("a pinch's hold on the feed text scale was released twice", {
          operation: "feed.text-scale.live-unbalanced",
          context: { base, drawn },
        });
        throw new Error("feed text scale: a live hold was released twice");
      }
      over = true;
      live = null;
      liveWritten = null;
      doc.documentElement.removeAttribute(FEED_TEXT_LIVE_ATTRIBUTE);
    };
    return {
      base,
      current: () => drawn,
      draw(scale) {
        if (over) {
          log.error("a pinch drew the feed text scale after its hold ended", {
            operation: "feed.text-scale.live-ended",
            context: { scale: String(scale) },
          });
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
        log.warn("ignored a non-finite or non-positive feed text scale", {
          operation: "feed.text-scale.invalid",
          context: { scale: String(scale) },
        });
        return;
      }
      pushed = scale;
      if (live !== null) {
        log.debug("kept a feed text scale pushed mid-pinch; the pinch's own scale is set when it ends", {
          operation: "feed.text-scale.kept-mid-pinch",
          context: { scale },
        });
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
        log.error("the daemon pushed a feed text scale range that is no range", {
          operation: "feed.text-scale.range-invalid",
          context: { min: String(next.min), max: String(next.max) },
        });
        throw new Error(`feed text scale: [${next.min}, ${next.max}] is no range`);
      }
      range = next;
    },
    beginLive() {
      if (range === null) {
        log.debug("a pinch began before the daemon pushed the scale's range; it draws nothing", {
          operation: "feed.text-scale.live-no-range",
          context: {},
        });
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
export function clampScale(scale: number, range: FeedTextScaleRange): number {
  const rounded = Math.round(scale * 1000) / 1000;
  return Math.min(range.max, Math.max(range.min, rounded));
}

/** The page's own scale: one per document, made on first use. */
export const pageFeedTextScale = perDocument(
  (doc): FeedTextScale =>
    createFeedTextScale({ doc, presence: pagePresence(), now: () => performance.now(), frame: nextFrame }),
);

/** Take SCALE, pushed by one of the page's feed watches. */
export function applyFeedTextScale(scale: number): void {
  pageFeedTextScale(document).apply(scale);
}

/** Take a feed watch's FeedTextScale push: its range, then its scale. */
export function applyFeedTextScalePush(push: { scale: number; minScale: number; maxScale: number }): void {
  pageFeedTextScale(document).setRange({ min: push.minScale, max: push.maxScale });
  applyFeedTextScale(push.scale);
}

/** Tell LISTENER each time this page lands a new scale, and each time its glide ends; answers the unsubscribe. */
export function onFeedTextScaleApplied(doc: Document, listener: () => void): () => void {
  return pageFeedTextScale(doc).onApplied(listener);
}

/** Tell LISTENER each frame a pinch writes a new live scale on this page; answers the unsubscribe. */
export function onFeedTextScaleLiveFrame(doc: Document, listener: () => void): () => void {
  return pageFeedTextScale(doc).onLiveFrame(listener);
}

/** The scale a pinch draws on DOC's page now, or null while no pinch holds it. */
export function feedTextLiveScale(doc: Document): number | null {
  return pageFeedTextScale(doc).liveScale();
}

/**
 * The scale a tree in DOC is measured at: the wider of the scale drawn now
 * (mid-glide, the transition's value) and the one the page is gliding to (the
 * root's own value), so a line wrapped to it fits at every size the glide
 * passes through. A scale that reads as no number is a defect in the page.
 */
export function feedTextScaleToMeasure(doc: Document): number {
  const root = doc.documentElement;
  const drawn = Number.parseFloat(root.ownerDocument.defaultView?.getComputedStyle(root).getPropertyValue(FEED_TEXT_SCALE_PROPERTY) ?? "");
  const target = Number.parseFloat(root.style.getPropertyValue(FEED_TEXT_SCALE_PROPERTY));
  const known = [drawn, target].filter((n) => Number.isFinite(n) && n > 0);
  if (known.length === 0) {
    log.error("the page's feed text scale reads as no number; no tree can be measured", {
      operation: "feed.text-scale.unreadable",
      context: { drawn: String(drawn), target: String(target) },
    });
    throw new Error("feed text scale: the page's scale reads as no number");
  }
  return Math.max(...known);
}
