/**
 * text-zoom — THE SIDEBAR'S TEXT ZOOM on the page that draws the rail: its
 * stream, its trackpad pinch, and its set, so the rail zooms exactly as the
 * feed does.
 *
 * - The daemon pushes the scale in force, with its clamp range, on the
 *   sidebar's own stream (agentrepl.v1.WatchSidebarTextScale, the WatchPage
 *   `sidebarTextScale` subscription); every push lands on the page's sidebar
 *   scale (sidebar-text-scale.ts).
 * - A pinch over the rail is the shared pinch (pinch-zoom.ts): drawn live once
 *   a frame, and set where it settled through agentrepl.v1.SetSidebarTextScale,
 *   which the daemon clamps, persists and pushes to every other sidebar.
 */
import { create } from "@bufbuild/protobuf";
import {
  SetSidebarTextScaleRequestSchema,
  SetSidebarTextScaleResponseSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_sidebar_text_scale_pb";
import {
  WatchSidebarTextScaleResponseSchema,
  type WatchSidebarTextScaleResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_sidebar_text_scale_pb";
import { reportedUnary } from "../rpc/control-call.js";
import type { DaemonContext } from "../rpc/context.js";
import { requireMessage, unreachablePushArm } from "../rpc/strict.js";
import { watchStream } from "../rpc/streams.js";
import { nextFrame } from "../frame.js";
import type { Presence } from "../presence.js";
import { installPinchZoom } from "../pinch-zoom.js";
import { applyTextScalePush, type TextScale } from "../text-scale.js";
import { createSidebarTextScale } from "./sidebar-text-scale.js";

/** The path a push is read at. */
const PUSH_PATH = "WatchSidebarTextScaleResponse.frame";

/** Set the sidebar text zoom to SCALE; answers whether the daemon took it (`reportedUnary` files a failure). */
export async function setSidebarTextScale(ctx: DaemonContext, scale: number): Promise<boolean> {
  const response = await reportedUnary(
    ctx,
    "zoom the sidebar text",
    "SetSidebarTextScale",
    (client) => client.setSidebarTextScale(create(SetSidebarTextScaleRequestSchema, { scale })),
    SetSidebarTextScaleResponseSchema,
  );
  return response !== undefined;
}

/** Take one push of the sidebar's zoom onto SCALE. */
export function takeSidebarTextScalePush(scale: TextScale, response: WatchSidebarTextScaleResponse): void {
  const frame = response.frame;
  if (frame.case !== "scale") return unreachablePushArm(PUSH_PATH, String(frame.case));
  applyTextScalePush(scale, requireMessage(frame.value, `${PUSH_PATH}.scale`));
}

/**
 * Zoom the RAIL's text: follow the daemon's scale and catch the pinch over
 * it, through CTX; answers the uninstall. PRESENCE says whether the rail's
 * page is on screen, so a hidden page lands the scale when it is shown (the
 * webhost's sidebar page is always on screen, `RAIL_ON_SCREEN`).
 */
export function installSidebarTextZoom(
  ctx: DaemonContext,
  rail: HTMLElement,
  presence: Pick<Presence, "shown" | "embedded" | "onChange">,
): () => void {
  const scale = createSidebarTextScale({ doc: rail.ownerDocument, presence, now: () => performance.now(), frame: nextFrame });
  const stream = watchStream<WatchSidebarTextScaleResponse>(ctx, {
    name: "WatchSidebarTextScale",
    schema: WatchSidebarTextScaleResponseSchema,
    open: (_client, signal) => ctx.streams.watch("sidebarTextScale", {}, signal),
    plannedEnding: (response) => response.frame.case === "ending",
    onPush: (response) => takeSidebarTextScalePush(scale, response),
  });
  const uninstallPinch = installPinchZoom({
    surface: "sidebar",
    box: rail,
    scale,
    set: (settled) => setSidebarTextScale(ctx, settled),
  });
  return () => {
    uninstallPinch();
    stream.cancel();
  };
}
