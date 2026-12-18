// @vitest-environment jsdom
/**
 * The feed's pinch: its set through agentrepl.v1.SetFeedTextScale. How the
 * pinch draws and ends is the shared pinch's (test/pinch-zoom.test.ts).
 */
import { describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import { Code, ConnectError } from "@connectrpc/connect";
import { SetFeedTextScaleResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_feed_text_scale_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import type { FailureKind } from "../../../proto/gen/ts/frontend/v1/failure_pb";
import { PINCH_ZOOM_SET, setFeedTextScale } from "../../src/feed/pinch-zoom.js";
import { recordingFailures } from "../failure-sink.js";
import { scriptedAppContext } from "../rpc/app-context.js";

describe("PINCH_ZOOM_SET", () => {
  it("names the feed's set pinch", () => {
    // Act / Assert
    expect(PINCH_ZOOM_SET).toBe("feed.pinch-zoom.set");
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
