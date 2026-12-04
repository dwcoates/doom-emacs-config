// @vitest-environment jsdom
/**
 * control-call — one control call a gesture makes, its failures on the chip.
 */
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import { Code, ConnectError } from "@connectrpc/connect";
import {
  SelectFeedRowRequestSchema,
  SelectFeedRowResponseSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_select_feed_row_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import type { FailureKind } from "../../../proto/gen/ts/frontend/v1/failure_pb";
import { controlCall, reportedUnary } from "../../src/rpc/control-call.js";
import { MalformedView } from "../../src/rpc/malformed.js";
import { SUCCESSOR_HEADER, registerWorkspaceMoved } from "../../src/rpc/moved.js";
import { scriptedAppContext } from "./app-context.js";
import { recordingFailures } from "../failure-sink.js";
import { captureLogRecords, forwardedRecord, forwardedRecords } from "../log-capture.js";

/** A page whose daemon answers SelectFeedRow through ANSWER. */
function page(answer: () => unknown): { ctx: ReturnType<typeof scriptedAppContext>; reported: FailureKind[] } {
  const sink = recordingFailures();
  const reported = sink.reports;
  const ctx = scriptedAppContext(
    { selectFeedRow: () => answer() as never },
    {
      workspace: create(WorkspaceRefSchema, { id: "ws-1", dir: "/w" }),
      failures: sink,
    },
  );
  return { ctx, reported };
}

/** One SelectFeedRow clear, made through controlCall. */
function clear(ctx: ReturnType<typeof scriptedAppContext>) {
  return controlCall(ctx, {
    rpc: "SelectFeedRow",
    what: "clear the selection",
    send: (client) =>
      client.selectFeedRow(create(SelectFeedRowRequestSchema, { workspace: ctx.workspace, move: { case: "clear", value: {} } })),
    schema: SelectFeedRowResponseSchema,
    result: (response) => response.result,
    refusals: { notSelectable: () => "that bubble cannot be selected" },
    refusedOperation: "test.control-call-refused",
    context: { move: "clear" },
  });
}

describe("controlCall", () => {
  it("answers the success arm's value", async () => {
    // Arrange
    const { ctx } = page(() =>
      create(SelectFeedRowResponseSchema, { result: { case: "success", value: { outcome: { case: "none", value: {} } } } }),
    );
    // Act
    const success = await clear(ctx);
    // Assert
    expect(success?.outcome.case).toBe("none");
  });

  it("files nothing on success", async () => {
    // Arrange
    const { ctx, reported } = page(() =>
      create(SelectFeedRowResponseSchema, { result: { case: "success", value: { outcome: { case: "none", value: {} } } } }),
    );
    // Act
    await clear(ctx);
    // Assert
    expect(reported).toEqual([]);
  });

  it("files a refusal on the chip and answers nothing", async () => {
    // Arrange
    const { ctx, reported } = page(() =>
      create(SelectFeedRowResponseSchema, { result: { case: "error", value: { cause: { case: "notSelectable", value: {} } } } }),
    );
    // Act
    const success = await clear(ctx);
    // Assert
    expect([success, reported.length]).toEqual([undefined, 1]);
  });

  it("records a refusal at error with the call's context and the arm", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { ctx } = page(() =>
      create(SelectFeedRowResponseSchema, { result: { case: "error", value: { cause: { case: "notSelectable", value: {} } } } }),
    );
    // Act
    await clear(ctx);
    // Assert
    const record = await forwardedRecord(capture, "test.control-call-refused");
    expect([record.level.case, record.context?.move, record.context?.arm]).toEqual(["error", "clear", "notSelectable"]);
  });

  it("files a daemon it cannot reach on the chip and answers nothing", async () => {
    // Arrange
    const { ctx, reported } = page(() => {
      throw new ConnectError("connection refused", Code.Unavailable);
    });
    // Act
    const success = await clear(ctx);
    // Assert
    expect([success, reported.length]).toEqual([undefined, 1]);
  });

  it("files nothing for a call refused during the quiet window of a deploy handover", async () => {
    // Arrange
    const { ctx, reported } = page(() =>
      create(SelectFeedRowResponseSchema, { result: { case: "success", value: { outcome: { case: "none", value: {} } } } }),
    );
    ctx.quiesce();
    // Act
    const success = await clear(ctx);
    // Assert
    expect([success, reported]).toEqual([undefined, []]);
  });

  it("files nothing for a call refused because the workspace was handed to a successor", async () => {
    // Arrange
    const { ctx, reported } = page(() => {
      throw new ConnectError("transferring_away", Code.FailedPrecondition, { [SUCCESSOR_HEADER]: "/sock/successor.sock" });
    });
    const uninstall = registerWorkspaceMoved(() => undefined);
    // Act
    const success = await clear(ctx);
    uninstall();
    // Assert
    expect([success, reported]).toEqual([undefined, []]);
  });

  it("refuses a result that sets no arm as malformed", async () => {
    // Arrange
    const { ctx } = page(() => create(SelectFeedRowResponseSchema, {}));
    // Act, Assert
    await expect(clear(ctx)).rejects.toThrow(MalformedView);
  });
});

/** One SelectFeedRow clear, made through reportedUnary. */
function reportedClear(ctx: ReturnType<typeof scriptedAppContext>) {
  return reportedUnary(
    ctx,
    "clear the selection",
    "SelectFeedRow",
    (client) => client.selectFeedRow(create(SelectFeedRowRequestSchema, { workspace: ctx.workspace, move: { case: "clear", value: {} } })),
    SelectFeedRowResponseSchema,
  );
}

describe("reportedUnary", () => {
  it("answers the daemon's response and files nothing", async () => {
    // Arrange
    const answer = create(SelectFeedRowResponseSchema, { result: { case: "success", value: { outcome: { case: "none", value: {} } } } });
    const { ctx, reported } = page(() => answer);
    // Act
    const response = await reportedClear(ctx);
    // Assert
    expect([response?.result.case, reported]).toEqual(["success", []]);
  });

  it("files a daemon it cannot reach on the chip in the reader's words and answers nothing", async () => {
    // Arrange
    const { ctx, reported } = page(() => {
      throw new ConnectError("connection refused", Code.Unavailable);
    });
    // Act
    const response = await reportedClear(ctx);
    // Assert
    expect(response).toBeUndefined();
    expect(JSON.stringify(reported)).toContain("clear the selection");
  });

  it("records the transport failure once through the unary call's logger", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { ctx } = page(() => {
      throw new ConnectError("connection refused", Code.Unavailable);
    });
    // Act
    await reportedClear(ctx);
    // Assert
    const failures = (await forwardedRecords(capture)).filter(
      (r) => r.context?.rpc === "SelectFeedRow" && (r.level.case === "error" || r.level.case === "warn"),
    );
    expect(failures).toHaveLength(1);
  });

  it("files nothing for a call refused during the quiet window of a deploy handover", async () => {
    // Arrange
    const { ctx, reported } = page(() => create(SelectFeedRowResponseSchema, {}));
    ctx.quiesce();
    // Act
    const response = await reportedClear(ctx);
    // Assert
    expect([response, reported]).toEqual([undefined, []]);
  });

  it("throws a failure that is no transport failure", async () => {
    // Arrange
    const { ctx } = page(() => create(SelectFeedRowResponseSchema, {}));
    // Act, Assert
    await expect(reportedClear(ctx)).rejects.toThrow(MalformedView);
  });
});

// THE ONE CHIP-FILING UNARY CALL: controlCall makes its call through
// reportedUnary rather than a catch of its own.
describe("reportedUnary's callers", () => {
  it.each(["src/rpc/control-call.ts", "src/feed/pinch-zoom.ts"])("%s calls through reportedUnary", (file) => {
    const source = readFileSync(resolve(process.cwd(), file), "utf8");
    expect(source).toContain("reportedUnary(");
  });
});
