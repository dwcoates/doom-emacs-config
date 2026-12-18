/**
 * sidebar-text-scale — THE SIDEBAR'S TEXT ZOOM, one surface of the shared
 * zoom (text-scale.ts, which holds how a zoom lands, glides and follows a
 * pinch), so the rail zooms exactly as the feed does.
 *
 * The daemon pushes the sidebar's scale on the sidebar's own stream
 * (agentrepl.v1.WatchSidebarTextScale, a WatchPage `sidebarTextScale`
 * subscription); every absolute rail font size multiplies
 * `--sidebar-text-scale` (see styles.css), and the rail's em sizes ride its
 * base.
 */
import type { Presence } from "../presence.js";
import { createTextScale, type TextScale, type TextScaleEnv, type TextScaleSurface } from "../text-scale.js";

/** The custom property every rail font size multiplies into. */
export const SIDEBAR_TEXT_SCALE_PROPERTY = "--sidebar-text-scale";

/** The attribute the document element wears while a pinch draws the rail's scale live. */
export const SIDEBAR_TEXT_LIVE_ATTRIBUTE = "data-sidebar-text-live";

/** The sidebar's zoom, as the shared zoom draws it. */
export const SIDEBAR_TEXT_SCALE_SURFACE: TextScaleSurface = {
  name: "sidebar",
  property: SIDEBAR_TEXT_SCALE_PROPERTY,
  liveAttribute: SIDEBAR_TEXT_LIVE_ATTRIBUTE,
};

/** The page's sidebar scale over ENV. */
export function createSidebarTextScale(env: Omit<TextScaleEnv, "surface">): TextScale {
  return createTextScale({ ...env, surface: SIDEBAR_TEXT_SCALE_SURFACE });
}

/**
 * The presence of a rail that is always on screen: the webhost's sidebar
 * page, which Emacs shows beside every workspace page and never hides or
 * shows, so its scale lands the moment it arrives.
 */
export const RAIL_ON_SCREEN: Pick<Presence, "shown" | "embedded" | "onChange"> = {
  embedded: false,
  shown: () => true,
  onChange: () => () => undefined,
};
