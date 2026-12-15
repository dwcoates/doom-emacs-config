// @vitest-environment jsdom
// The reader's own input on the feed is reported as their interaction with
// the workspace, once per gesture. See src/feed/interaction-report.ts.
import { create } from "@bufbuild/protobuf";
import { afterEach, beforeEach, describe, expect, it } from "vitest";

import {
  ReportUserInteractionNotYetAdoptedSchema,
  ReportUserInteractionResponseSchema,
  ReportUserInteractionTransferringAwaySchema,
  type ReportUserInteractionRequest,
  type ReportUserInteractionResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_report_user_interaction_pb";
import {
  INTERACTION_REPORT_SPACING_MS,
  READER_SCROLL_WINDOW_MS,
  installFeedInteractionReport,
  type InteractionReportContext,
} from "../../src/feed/interaction-report.js";
import { createLocalFailures } from "../../src/failure/local.js";
import type { AgentReplClient } from "../../src/rpc/client.js";
import { workspaceRef } from "../../src/rpc/workspace-ref.js";
import { READER_INPUTS } from "../../src/scroll.js";
import { captureLogRecords, forwardedRecord, forwardedRecords, type LogCapture } from "../log-capture.js";

let sent: ReportUserInteractionRequest[];
let answer: () => Promise<ReportUserInteractionResponse>;
let nowMs: number;
let quiesced: boolean;
let box: HTMLElement;
let uninstall: () => void;
let capture: LogCapture;
let top: number;

const PAGE_PX = 800;

function success(): ReportUserInteractionResponse {
  return create(ReportUserInteractionResponseSchema, { result: { case: "success", value: {} } });
}

/** A context whose client records ReportUserInteraction and whose clock is `nowMs`. */
function context(): InteractionReportContext {
  const client = {
    reportUserInteraction: async (request: ReportUserInteractionRequest) => {
      sent.push(request);
      return answer();
    },
  } as unknown as AgentReplClient;
  return {
    client,
    failures: createLocalFailures(),
    isQuiesced: () => quiesced,
    isAdopting: () => false,
    awaitAdopted: () => Promise.resolve(),
    workspace: workspaceRef("ws-1", "/w"),
    ticker: { now: () => nowMs, subscribe: () => () => {} },
  };
}

async function flush(): Promise<void> {
  for (let i = 0; i < 5; i += 1) await Promise.resolve();
}

/** The reader's input of KIND on the feed, with no movement yet. */
function readerInput(kind: string = "wheel"): void {
  // A key is a KeyboardEvent, as the page's own key handlers expect of one.
  box.dispatchEvent(kind === "keydown" ? new KeyboardEvent(kind, { bubbles: true, key: "PageDown" }) : new Event(kind, { bubbles: true }));
}

/** The feed moving by PX, as its scroll event reports. */
function moveBy(px: number): void {
  top += px;
  box.dispatchEvent(new Event("scroll"));
}

/** One gesture that scrolls a full page of the feed. */
function input(kind: string = "wheel"): void {
  readerInput(kind);
  moveBy(PAGE_PX);
}

beforeEach(() => {
  sent = [];
  answer = async () => success();
  nowMs = 100_000;
  quiesced = false;
  box = document.createElement("div");
  top = 0;
  Object.defineProperty(box, "clientHeight", { configurable: true, get: () => PAGE_PX });
  Object.defineProperty(box, "scrollTop", { configurable: true, get: () => top });
  document.body.appendChild(box);
  capture = captureLogRecords("debug");
  uninstall = installFeedInteractionReport(context(), box);
});

afterEach(() => {
  uninstall();
  box.remove();
});

describe("installFeedInteractionReport", () => {
  it.each([...READER_INPUTS])("reports a %s on the feed as the reader scrolling it", async (kind) => {
    // Act
    input(kind);
    await flush();

    // Assert
    expect(sent.map((r) => [r.workspace?.id, r.interaction?.kind.case])).toEqual([["ws-1", "feedScrolled"]]);
  });

  it("reports nothing for a scroll the page makes itself", async () => {
    // Act: a programmatic move raises a scroll event and no reader input.
    box.dispatchEvent(new Event("scroll"));
    await flush();

    // Assert
    expect(sent).toEqual([]);
  });

  it("reports nothing for less than a page of scrolling", async () => {
    // Act
    readerInput();
    moveBy(PAGE_PX - 1);
    await flush();

    // Assert
    expect(sent).toEqual([]);
  });

  it("reports once the reader's scrolling adds up to a page", async () => {
    // Act
    readerInput();
    moveBy(PAGE_PX / 2);
    moveBy(PAGE_PX / 2);
    await flush();

    // Assert
    expect(sent).toHaveLength(1);
  });

  it("counts scrolling up as distance travelled", async () => {
    // Arrange: the page has itself followed output to the bottom.
    moveBy(PAGE_PX);
    readerInput();

    // Act
    moveBy(-PAGE_PX);
    await flush();

    // Assert
    expect(sent).toHaveLength(1);
  });

  it("adds up a page across gestures within the report's reach", async () => {
    // Act
    readerInput();
    moveBy(PAGE_PX / 2);
    nowMs += 10_000;
    readerInput();
    moveBy(PAGE_PX / 2);
    await flush();

    // Assert
    expect(sent).toHaveLength(1);
  });

  it("counts no movement the page makes itself", async () => {
    // Act: a page's own scroll with no reader input at all.
    moveBy(PAGE_PX * 3);
    await flush();

    // Assert
    expect(sent).toEqual([]);
  });

  it("counts no movement once the reader's momentum window has passed", async () => {
    // Arrange
    readerInput();
    nowMs += READER_SCROLL_WINDOW_MS + 1;

    // Act: the page follows new output long after the reader's last input.
    moveBy(PAGE_PX * 3);
    await flush();

    // Assert
    expect(sent).toEqual([]);
  });

  it("counts the movement of a pointer held down, as a drag of the scroll bar", async () => {
    // Arrange
    readerInput("pointerdown");
    nowMs += READER_SCROLL_WINDOW_MS * 5;

    // Act
    moveBy(PAGE_PX);
    await flush();

    // Assert
    expect(sent).toHaveLength(1);
  });

  it("stops counting once the pressed pointer is released", async () => {
    // Arrange
    readerInput("pointerdown");
    window.dispatchEvent(new Event("pointerup"));
    nowMs += READER_SCROLL_WINDOW_MS + 1;

    // Act
    moveBy(PAGE_PX);
    await flush();

    // Assert
    expect(sent).toEqual([]);
  });

  it("reports a gesture once, however many inputs it carries", async () => {
    // Act
    input();
    await flush();
    nowMs += INTERACTION_REPORT_SPACING_MS - 1;
    input();
    await flush();

    // Assert
    expect(sent).toHaveLength(1);
  });

  it("reports the next gesture once the spacing has passed", async () => {
    // Arrange
    input();
    await flush();

    // Act
    nowMs += INTERACTION_REPORT_SPACING_MS;
    input();
    await flush();

    // Assert
    expect(sent).toHaveLength(2);
  });

  it("drops an input while a report is in flight", async () => {
    // Arrange: the first report's answer is held.
    let release!: () => void;
    answer = () => new Promise((resolve) => (release = () => resolve(success())));
    input();
    await flush();

    // Act
    nowMs += INTERACTION_REPORT_SPACING_MS;
    input();
    await flush();
    release();
    await flush();

    // Assert
    expect(sent).toHaveLength(1);
  });

  it("records a refusal at error, and the next gesture reports again", async () => {
    // Arrange
    answer = async () =>
      create(ReportUserInteractionResponseSchema, {
        result: { case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } },
      });

    // Act
    input();
    await flush();
    nowMs += INTERACTION_REPORT_SPACING_MS;
    input();
    await flush();

    // Assert
    expect((await forwardedRecord(capture, "feed.interaction-refused")).level.case).toBe("error");
    expect(sent).toHaveLength(2);
  });

  it("records a not-yet-adopted handover arm at info, never as a refusal", async () => {
    // Arrange
    answer = async () =>
      create(ReportUserInteractionResponseSchema, {
        result: {
          case: "error",
          value: { cause: { case: "notYetAdopted", value: create(ReportUserInteractionNotYetAdoptedSchema, {}) } },
        },
      });

    // Act
    input("pointerdown");
    await flush();

    // Assert
    const records = await forwardedRecords(capture);
    const handover = records.filter((r) => r.operation === "feed.interaction-handover");
    expect(handover).toHaveLength(1);
    expect(handover[0]?.level.case).toBe("info");
    expect(handover[0]?.context).toEqual(expect.objectContaining({ input: "pointerdown", arm: "notYetAdopted" }));
    expect(records.filter((r) => r.operation === "feed.interaction-refused")).toEqual([]);
  });

  it("records a transferring-away arm on a workspace page at error, as that page's move notice", async () => {
    // Arrange: the workspace page's context has no clientAt.
    answer = async () =>
      create(ReportUserInteractionResponseSchema, {
        result: {
          case: "error",
          value: {
            cause: {
              case: "transferringAway",
              value: create(ReportUserInteractionTransferringAwaySchema, { address: "127.0.0.1:9" }),
            },
          },
        },
      });

    // Act
    input();
    await flush();

    // Assert
    const records = await forwardedRecords(capture);
    expect(records.find((r) => r.operation === "feed.interaction-refused")?.level.case).toBe("error");
    expect(records.filter((r) => r.operation === "feed.interaction-handover")).toEqual([]);
  });

  it("records a report a quiesced page could not send at info", async () => {
    // Arrange
    quiesced = true;

    // Act
    input();
    await flush();

    // Assert
    expect(sent).toEqual([]);
    expect((await forwardedRecord(capture, "feed.interaction-unsent")).level.case).toBe("info");
  });

  it("stops reporting once uninstalled", async () => {
    // Act
    uninstall();
    input();
    await flush();

    // Assert
    expect(sent).toEqual([]);
  });
});
