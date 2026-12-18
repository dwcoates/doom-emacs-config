// @vitest-environment jsdom
/**
 * pinch-zoom — the trackpad pinch zooms the feed text, drawn live and set once
 * it ends, whether it arrives as WebKit's GestureEvents or as ctrl+wheel.
 */
import { afterEach, describe, expect, it, vi } from "vitest";
import { create } from "@bufbuild/protobuf";
import { Code, ConnectError } from "@connectrpc/connect";
import { SetFeedTextScaleResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_feed_text_scale_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import type { FailureKind } from "../../../proto/gen/ts/frontend/v1/failure_pb";
import {
  FEED_TEXT_LIVE_ATTRIBUTE,
  FEED_TEXT_SCALE_PROPERTY,
  createFeedTextScale,
} from "../../src/feed/feed-text-scale.js";
import {
  PINCH_WHEEL_STEP_CAP_PX,
  PINCH_ZOOM_SET,
  installPinchZoom,
  setFeedTextScale,
} from "../../src/feed/pinch-zoom.js";
import { WHEEL_QUIET_FRAMES } from "../../src/wheel-quiet.js";
import { frameQueue } from "../frame-queue.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";
import { recordingFailures } from "../failure-sink.js";
import { scriptedAppContext } from "../rpc/app-context.js";

/** The frames the page's live scale is written at, apart from the wheel's quiet count. */
let paint = frameQueue();

/** The scale the page draws once the frame the pinch asked for has run. */
function drawn(): string {
  paint.drain();
  return document.documentElement.style.getPropertyValue(FEED_TEXT_SCALE_PROPERTY);
}

/** A shown page at scale 1 over [0.5, 3], a feed box with the pinch on it, and its set. */
function arrange(took = true) {
  const box = document.createElement("div");
  Object.defineProperty(box, "clientHeight", { value: 600, configurable: true });
  document.body.append(box);
  paint = frameQueue();
  const scale = createFeedTextScale({
    doc: document,
    presence: { embedded: false, shown: () => true, onChange: () => () => undefined },
    now: () => 0,
    frame: paint.frame,
  });
  scale.apply(1);
  scale.setRange({ min: 0.5, max: 3 });
  const frames = frameQueue();
  const set = vi.fn(async (_scale: number) => took);
  const uninstall = installPinchZoom({ box, scale, set, frame: frames.frame });
  /** Dispatch a GestureEvent of TYPE carrying SCALE; answers it. */
  const gesture = (type: string, spread = 1): Event => {
    const e = new Event(type, { bubbles: true, cancelable: true });
    Object.defineProperty(e, "scale", { value: spread });
    box.dispatchEvent(e);
    return e;
  };
  /** Dispatch a wheel of DELTA_Y pixels, ctrl held when CTRL; answers it. */
  const wheel = (deltaY: number, ctrl = true): WheelEvent => {
    const e = new Event("wheel", { bubbles: true, cancelable: true }) as WheelEvent;
    Object.defineProperty(e, "deltaY", { value: deltaY });
    Object.defineProperty(e, "deltaMode", { value: 0 });
    Object.defineProperty(e, "ctrlKey", { value: ctrl });
    box.dispatchEvent(e);
    return e;
  };
  /** Run N frames. */
  const run = (n: number): void => {
    for (let i = 0; i < n; i += 1) frames.run();
  };
  return { box, scale, set, uninstall, gesture, wheel, run };
}

/** Let the set's promise settle. */
async function settle(): Promise<void> {
  await Promise.resolve();
  await Promise.resolve();
}

afterEach(() => {
  document.body.innerHTML = "";
  document.documentElement.style.removeProperty(FEED_TEXT_SCALE_PROPERTY);
  document.documentElement.removeAttribute(FEED_TEXT_LIVE_ATTRIBUTE);
});

describe("installPinchZoom: WebKit's GestureEvents", () => {
  it("draws the fingers' spread times the scale the pinch began at", () => {
    // Arrange
    const { gesture } = arrange();
    gesture("gesturestart");
    // Act
    gesture("gesturechange", 1.5);
    // Assert
    expect(drawn()).toBe("1.5");
  });

  it("draws without the glide while the fingers move", () => {
    // Arrange
    const { gesture } = arrange();
    // Act
    gesture("gesturestart");
    // Assert
    expect(document.documentElement.hasAttribute(FEED_TEXT_LIVE_ATTRIBUTE)).toBe(true);
  });

  it("prevents the platform's own zoom", () => {
    // Arrange
    const { gesture } = arrange();
    // Act
    const events = [gesture("gesturestart"), gesture("gesturechange", 1.2), gesture("gestureend", 1.2)];
    // Assert
    expect(events.map((e) => e.defaultPrevented)).toEqual([true, true, true]);
  });

  it("sets the scale it settled at once the fingers lift", () => {
    // Arrange
    const { gesture, set } = arrange();
    gesture("gesturestart");
    gesture("gesturechange", 1.25);
    // Act
    gesture("gestureend", 1.25);
    // Assert
    expect(set.mock.calls).toEqual([[1.25]]);
  });

  it("sets nothing before the fingers lift", () => {
    // Arrange
    const { gesture, set } = arrange();
    gesture("gesturestart");
    // Act
    gesture("gesturechange", 1.25);
    // Assert
    expect(set).not.toHaveBeenCalled();
  });

  it("sets nothing for a pinch that ends where it began", () => {
    // Arrange
    const { gesture, set } = arrange();
    gesture("gesturestart");
    gesture("gesturechange", 1.4);
    gesture("gesturechange", 1);
    // Act
    gesture("gestureend", 1);
    // Assert
    expect(set).not.toHaveBeenCalled();
  });

  it("clamps the live scale to the daemon's range", () => {
    // Arrange
    const { gesture } = arrange();
    gesture("gesturestart");
    // Act
    gesture("gesturechange", 10);
    // Assert
    expect(drawn()).toBe("3");
  });

  it("records the set pinch at info with where it went", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { gesture } = arrange();
    gesture("gesturestart");
    gesture("gesturechange", 2);
    // Act
    gesture("gestureend", 2);
    // Assert
    const record = await forwardedRecord(capture, PINCH_ZOOM_SET);
    expect([record.level.case, record.context?.input, record.context?.from, record.context?.to]).toEqual(["info", "gesture", 1, 2]);
  });

  it("takes a ctrl+wheel WebKit sends during the gesture as the gesture's", () => {
    // Arrange
    const { gesture, wheel } = arrange();
    gesture("gesturestart");
    gesture("gesturechange", 1.5);
    // Act
    const e = wheel(-5);
    // Assert
    expect([drawn(), e.defaultPrevented]).toEqual(["1.5", true]);
  });
});

describe("installPinchZoom: ctrl+wheel", () => {
  it("draws the factor exp(-deltaY / 100)", () => {
    // Arrange
    const { wheel } = arrange();
    // Act
    wheel(-5);
    // Assert
    expect(drawn()).toBe(String(Math.round(Math.exp(0.05) * 1000) / 1000));
  });

  it("compounds each event onto the scale drawn", () => {
    // Arrange
    const { wheel } = arrange();
    wheel(-5);
    const first = Number(drawn());
    // Act
    wheel(-5);
    // Assert
    expect(drawn()).toBe(String(Math.round(first * Math.exp(0.05) * 1000) / 1000));
  });

  it("caps a mouse wheel's notch at the step cap", () => {
    // Arrange
    const { wheel } = arrange();
    // Act
    wheel(-120);
    // Assert
    expect(drawn()).toBe(String(Math.round(Math.exp(PINCH_WHEEL_STEP_CAP_PX / 100) * 1000) / 1000));
  });

  it("prevents the platform's own zoom", () => {
    // Arrange
    const { wheel } = arrange();
    // Act
    const e = wheel(-5);
    // Assert
    expect(e.defaultPrevented).toBe(true);
  });

  it("leaves a wheel without ctrl to scroll", () => {
    // Arrange
    const { wheel, set, run } = arrange();
    // Act
    const e = wheel(-5, false);
    run(WHEEL_QUIET_FRAMES);
    // Assert
    expect([e.defaultPrevented, drawn(), set.mock.calls.length]).toEqual([false, "1", 0]);
  });

  it("sets the scale it settled at once the wheel goes quiet", () => {
    // Arrange
    const { wheel, set, run } = arrange();
    wheel(-5);
    // Act
    run(WHEEL_QUIET_FRAMES);
    // Assert
    expect(set.mock.calls).toEqual([[Number(drawn())]]);
  });

  it("sets nothing while the wheel still comes", () => {
    // Arrange
    const { wheel, set, run } = arrange();
    wheel(-5);
    run(WHEEL_QUIET_FRAMES - 1);
    // Act
    wheel(-5);
    run(WHEEL_QUIET_FRAMES - 1);
    // Assert
    expect(set).not.toHaveBeenCalled();
  });

  it("hands a wheel stream on to a gesture WebKit begins for the same pinch", () => {
    // Arrange
    const { gesture, wheel, set, run } = arrange();
    wheel(-5);
    const fromWheel = Number(drawn());
    // Act
    gesture("gesturestart");
    gesture("gesturechange", 2);
    run(WHEEL_QUIET_FRAMES);
    gesture("gestureend", 2);
    // Assert
    expect(set.mock.calls).toEqual([[Math.round(fromWheel * 2 * 1000) / 1000]]);
  });
});

describe("installPinchZoom: what a pinch cannot do", () => {
  it("draws nothing while the page has no range yet", () => {
    // Arrange
    const box = document.createElement("div");
    document.body.append(box);
    paint = frameQueue();
    const scale = createFeedTextScale({
      doc: document,
      presence: { embedded: false, shown: () => true, onChange: () => () => undefined },
      now: () => 0,
      frame: paint.frame,
    });
    scale.apply(1);
    const set = vi.fn(async () => true);
    installPinchZoom({ box, scale, set, frame: frameQueue().frame });
    const start = new Event("gesturestart", { cancelable: true });
    const change = new Event("gesturechange", { cancelable: true });
    Object.defineProperty(change, "scale", { value: 2 });
    // Act
    box.dispatchEvent(start);
    box.dispatchEvent(change);
    box.dispatchEvent(new Event("gestureend", { cancelable: true }));
    // Assert
    expect([drawn(), set.mock.calls.length]).toEqual(["1", 0]);
  });

  it("draws the daemon's scale again when the set is not taken", async () => {
    // Arrange
    const { gesture } = arrange(false);
    gesture("gesturestart");
    gesture("gesturechange", 2);
    // Act
    gesture("gestureend", 2);
    await settle();
    // Assert
    expect(drawn()).toBe("1");
  });

  it("records a set that was not taken at info", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { gesture } = arrange(false);
    gesture("gesturestart");
    gesture("gesturechange", 2);
    // Act
    gesture("gestureend", 2);
    await settle();
    // Assert
    const record = await forwardedRecord(capture, "feed.pinch-zoom.reverted");
    expect([record.level.case, record.context?.to]).toEqual(["info", 2]);
  });

  it("sets nothing and draws the daemon's scale again when the feed goes away mid-pinch", () => {
    // Arrange
    const { gesture, set, uninstall } = arrange();
    gesture("gesturestart");
    gesture("gesturechange", 2);
    // Act
    uninstall();
    // Assert
    expect([set.mock.calls.length, drawn(), document.documentElement.hasAttribute(FEED_TEXT_LIVE_ATTRIBUTE)]).toEqual([0, "1", false]);
  });

  it("stops catching the pinch once uninstalled", () => {
    // Arrange
    const { wheel, uninstall } = arrange();
    uninstall();
    // Act
    const e = wheel(-5);
    // Assert
    expect([e.defaultPrevented, drawn()]).toEqual([false, "1"]);
  });
});

describe("setFeedTextScale", () => {
  /** A page whose daemon answers SetFeedTextScale through ANSWER. */
  function page(answer: () => unknown): { ctx: ReturnType<typeof scriptedAppContext>; reported: FailureKind[] } {
    const sink = recordingFailures();
    const ctx = scriptedAppContext(
      { setFeedTextScale: () => answer() as never },
      { workspace: create(WorkspaceRefSchema, { id: "ws-1", dir: "/w" }), failures: sink },
    );
    return { ctx, reported: sink.reports };
  }

  it("answers that the daemon took the scale", async () => {
    // Arrange
    const { ctx, reported } = page(() => create(SetFeedTextScaleResponseSchema, { scale: 1.5 }));
    // Act
    const took = await setFeedTextScale(ctx, 1.5);
    // Assert
    expect([took, reported]).toEqual([true, []]);
  });

  it("answers no and files the chip when the daemon cannot be reached", async () => {
    // Arrange
    const { ctx, reported } = page(() => {
      throw new ConnectError("connection refused", Code.Unavailable);
    });
    // Act
    const took = await setFeedTextScale(ctx, 1.5);
    // Assert
    expect([took, reported.length]).toEqual([false, 1]);
  });
});
