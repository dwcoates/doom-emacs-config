/**
 * The feed's trackpad pinch: the shared pinch (pinch-zoom.ts) over the feed's
 * scroll box, drawing the feed's zoom (feed-text-scale.ts) and setting it
 * through agentrepl.v1.SetFeedTextScale. The feed's own scroll anchoring
 * (scroll.ts `TailFollow`, the `prependCompensation` cause) holds the first
 * row the reader sees at its place, or the tail when the view stands there.
 */
import { create } from "@bufbuild/protobuf";
import {
  SetFeedTextScaleRequestSchema,
  SetFeedTextScaleResponseSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_feed_text_scale_pb";
import { reportedUnary } from "../rpc/control-call.js";
import type { AppContext } from "../rpc/context.js";
import { installPinchZoom, pinchZoomSet } from "../pinch-zoom.js";
import { pageFeedTextScale } from "./feed-text-scale.js";

/** The operation a pinch that set a new feed scale is recorded under. */
export const PINCH_ZOOM_SET = pinchZoomSet("feed");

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
    surface: "feed",
    box,
    scale: pageFeedTextScale(box.ownerDocument),
    set: (scale) => setFeedTextScale(ctx, scale),
  });
}
