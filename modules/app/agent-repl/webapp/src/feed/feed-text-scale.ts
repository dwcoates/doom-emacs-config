/**
 * feed-text-scale — THE FEED'S TEXT ZOOM, one surface of the shared zoom
 * (text-scale.ts, which holds how a zoom lands, glides and follows a pinch).
 *
 * The daemon pushes the feed's scale on every feed watch
 * (frontend.v1.FeedTextScale); every feed-scroll font size multiplies
 * `--feed-text-scale` (see styles.css). A scale moves every tree's drawn
 * widths, so the trees redraw on `onFeedTextScaleApplied`, rewrap live on
 * `onFeedTextScaleLiveFrame`, and are measured at `feedTextScaleToMeasure`,
 * the WIDER of the size drawn now and the size the glide is going to, so no
 * line a tree wraps is ever wider than the budget while the glide runs.
 */
import { createLogger } from "../log.js";
import { perDocument } from "../per-document.js";
import { pagePresence } from "../presence.js";
import { nextFrame } from "../frame.js";
import {
  applyTextScalePush,
  createTextScale,
  textScaleApplied,
  type TextScale,
  type TextScaleEnv,
  type TextScalePush,
  type TextScaleSurface,
} from "../text-scale.js";

export { clampScale, type LiveScale, type TextScaleRange as FeedTextScaleRange } from "../text-scale.js";

const log = createLogger("webapp.feed.feed-text-scale");

/** The custom property every feed font-size multiplies into. */
export const FEED_TEXT_SCALE_PROPERTY = "--feed-text-scale";

/** The attribute the document element wears while a pinch draws the scale live. */
export const FEED_TEXT_LIVE_ATTRIBUTE = "data-feed-text-live";

/** The feed's zoom, as the shared zoom draws it. */
export const FEED_TEXT_SCALE_SURFACE: TextScaleSurface = {
  name: "feed",
  property: FEED_TEXT_SCALE_PROPERTY,
  liveAttribute: FEED_TEXT_LIVE_ATTRIBUTE,
};

/** The operation every scale this page lands is recorded under. */
export const FEED_TEXT_SCALE_APPLIED = textScaleApplied("feed");

/** A page's feed text scale. */
export type FeedTextScale = TextScale;

/** What a page's feed scale needs: its document, whether it is shown, a clock, and frames. */
export type FeedTextScaleEnv = Omit<TextScaleEnv, "surface">;

/** The page's feed scale over ENV. */
export function createFeedTextScale(env: FeedTextScaleEnv): FeedTextScale {
  return createTextScale({ ...env, surface: FEED_TEXT_SCALE_SURFACE });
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
export function applyFeedTextScalePush(push: TextScalePush): void {
  applyTextScalePush(pageFeedTextScale(document), push);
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
