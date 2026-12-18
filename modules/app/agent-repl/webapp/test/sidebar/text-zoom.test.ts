// @vitest-environment jsdom
/**
 * text-zoom — the sidebar's zoom on the page that draws the rail: the
 * daemon's scale lands on the rail, a pinch over the rail sets the scale it
 * settled at, and a set the daemon cannot take files the chip.
 */
import { afterEach, describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import { Code, ConnectError, createRouterTransport, type ServiceImpl } from "@connectrpc/connect";
import { AgentRepl } from "../../../proto/gen/ts/agentrepl/v1/service_pb";
import { SetSidebarTextScaleResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_sidebar_text_scale_pb";
import { WatchSidebarTextScaleResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_sidebar_text_scale_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { createAgentReplClient } from "../../src/rpc/client.js";
import { UnknownPushArm } from "../../src/rpc/malformed.js";
import { RAIL_ON_SCREEN, SIDEBAR_TEXT_LIVE_ATTRIBUTE, SIDEBAR_TEXT_SCALE_PROPERTY, createSidebarTextScale } from "../../src/sidebar/sidebar-text-scale.js";
import type { PresenceCause } from "../../src/presence.js";
import { frameQueue } from "../frame-queue.js";
import { installSidebarTextZoom, setSidebarTextScale, takeSidebarTextScalePush } from "../../src/sidebar/text-zoom.js";
import { recordingFailures } from "../failure-sink.js";
import { testAppContext } from "../rpc/app-context.js";
import { awaitDom, recorded } from "../events.js";
import { fakeTicker, NOW } from "./harness.js";

/** A page whose daemon answers IMPL, filing its failures in the sink answered. */
function page(impl: Partial<ServiceImpl<typeof AgentRepl>>) {
  const sink = recordingFailures();
  const transport = createRouterTransport(({ service }) => service(AgentRepl, impl));
  const ctx = testAppContext({
    client: createAgentReplClient(transport),
    workspace: create(WorkspaceRefSchema, { id: "ws-1", dir: "/w" }),
    ticker: fakeTicker(NOW),
    failures: sink,
    composerEnabled: false,
  });
  return { ctx, reported: sink.reports };
}

/** Resolves once the page's sidebar draws SCALE (the root's style changes). */
function drawnAs(scale: string): Promise<true> {
  return awaitDom(document.documentElement, `the sidebar to draw ${scale}`, () => (drawn() === scale ? true : null));
}

/** The scale the page's sidebar draws. */
function drawn(): string {
  return document.documentElement.style.getPropertyValue(SIDEBAR_TEXT_SCALE_PROPERTY);
}

/** Dispatch a GestureEvent of TYPE carrying SPREAD over EL. */
function gesture(el: HTMLElement, type: string, spread = 1): void {
  const e = new Event(type, { bubbles: true, cancelable: true });
  Object.defineProperty(e, "scale", { value: spread });
  el.dispatchEvent(e);
}

afterEach(() => {
  document.body.innerHTML = "";
  document.documentElement.style.removeProperty(SIDEBAR_TEXT_SCALE_PROPERTY);
  document.documentElement.removeAttribute(SIDEBAR_TEXT_LIVE_ATTRIBUTE);
});

describe("setSidebarTextScale", () => {
  it("answers that the daemon took the scale", async () => {
    // Arrange
    const { ctx, reported } = page({ setSidebarTextScale: () => create(SetSidebarTextScaleResponseSchema, { scale: 1.5 }) });
    // Act
    const took = await setSidebarTextScale(ctx, 1.5);
    // Assert
    expect([took, reported]).toEqual([true, []]);
  });

  it("answers no and files the chip when the daemon cannot be reached", async () => {
    // Arrange
    const { ctx, reported } = page({
      setSidebarTextScale: () => {
        throw new ConnectError("connection refused", Code.Unavailable);
      },
    });
    // Act
    const took = await setSidebarTextScale(ctx, 1.5);
    // Assert
    expect([took, reported.length]).toEqual([false, 1]);
  });
});

/** A sidebar scale on the rail's page, always on screen. */
function railScale() {
  return createSidebarTextScale({ doc: document, presence: RAIL_ON_SCREEN, now: () => 0, frame: frameQueue().frame });
}

describe("takeSidebarTextScalePush", () => {
  it("lands a scale push on the page's sidebar", () => {
    // Act
    takeSidebarTextScalePush(railScale(), create(WatchSidebarTextScaleResponseSchema, { frame: { case: "scale", value: { scale: 1.25, minScale: 0.5, maxScale: 3 } } }));
    // Assert
    expect(drawn()).toBe("1.25");
  });

  it("refuses a push whose arm this build cannot read as forward skew", () => {
    // Act / Assert
    expect(() => takeSidebarTextScalePush(railScale(), create(WatchSidebarTextScaleResponseSchema, {}))).toThrow(UnknownPushArm);
  });
});

describe("installSidebarTextZoom", () => {
  /** A rail over a daemon that pushes SCALE and records every set, on a page PRESENCE says is shown or not. */
  function arrange(scale: number, presence: Parameters<typeof installSidebarTextZoom>[2] = RAIL_ON_SCREEN) {
    const sets = recorded<number>();
    const { ctx } = page({
      watchSidebarTextScale: async function* () {
        yield create(WatchSidebarTextScaleResponseSchema, { frame: { case: "scale", value: { scale, minScale: 0.5, maxScale: 3 } } });
        await new Promise<never>(() => undefined);
      },
      setSidebarTextScale: (request) => {
        sets.record(request.scale);
        return create(SetSidebarTextScaleResponseSchema, { scale: request.scale });
      },
    });
    const rail = document.createElement("nav");
    document.body.append(rail);
    const uninstall = installSidebarTextZoom(ctx, rail, presence);
    return { rail, sets, uninstall };
  }

  it("draws the scale the daemon pushes", async () => {
    // Arrange / Act
    const { uninstall } = arrange(1.4);
    // Assert
    await drawnAs("1.4");
    uninstall();
  });

  it("keeps the daemon's scale on a page nobody sees, and draws it once the page is shown", async () => {
    // Arrange
    let shown = false;
    const listeners: ((seen: boolean, cause: PresenceCause) => void)[] = [];
    const presence = {
      embedded: true,
      shown: () => shown,
      onChange: (listener: (seen: boolean, cause: PresenceCause) => void) => {
        listeners.push(listener);
        return () => undefined;
      },
    };
    const { uninstall } = arrange(1.4, presence);
    await new Promise((resolve) => setTimeout(resolve, 0));
    const hidden = drawn();
    // Act
    shown = true;
    for (const listener of listeners) listener(true, "host");
    // Assert
    expect([hidden, drawn()]).toEqual(["", "1.4"]);
    uninstall();
  });

  it("sets the scale a pinch over the rail settled at", async () => {
    // Arrange
    const { rail, sets, uninstall } = arrange(1.4);
    await drawnAs("1.4");
    gesture(rail, "gesturestart");
    gesture(rail, "gesturechange", 1.5);
    // Act
    gesture(rail, "gestureend", 1.5);
    // Assert
    await sets.reached(1);
    expect(sets.calls).toEqual([2.1]);
    expect(drawn()).toBe("2.1");
    uninstall();
  });

  it("stops catching the pinch once uninstalled", async () => {
    // Arrange
    const { rail, sets, uninstall } = arrange(1.4);
    await drawnAs("1.4");
    uninstall();
    // Act
    gesture(rail, "gesturestart");
    gesture(rail, "gesturechange", 1.5);
    gesture(rail, "gestureend", 1.5);
    // Assert
    await Promise.resolve();
    expect([sets.calls, drawn()]).toEqual([[], "1.4"]);
  });
});
