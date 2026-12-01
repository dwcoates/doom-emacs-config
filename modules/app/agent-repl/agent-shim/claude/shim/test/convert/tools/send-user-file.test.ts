/**
 * The send-user-file converter. The call names files and a caption and the
 * vendor answers in prose, so what matters is that every arm carries the
 * request (the settled ones restating it), that the returned text is carried
 * verbatim, and that a failed delivery is the failure arm.
 */
import { create } from "@bufbuild/protobuf";
import { describe, expect, it } from "vitest";
import { toolResultText } from "../../../src/convert/entries.js";
import { sendUserFileConverter } from "../../../src/convert/tools/send-user-file.js";
import type { PendingCall, ToolOutcome } from "../../../src/convert/tool-calls.js";
import { conversationv1 } from "../../../src/proto.js";

const AGENT_ID = create(conversationv1.AgentIdSchema, { value: "session-1" });

const CALL: PendingCall = {
  toolUseId: "toolu_send",
  toolName: "SendUserFile",
  input: {
    files: ["/tmp/report.md", "/tmp/plot.png"],
    caption: "The report and its plot",
    status: "normal",
    display: "render",
  },
  startedAtMs: 1_700_000_000_000,
  agentId: AGENT_ID,
};

const DELIVERED = "2 files delivered to user.\n  /tmp/report.md → file_uuid: a\n  /tmp/plot.png → file_uuid: b";

function outcomeWith(
  content: conversationv1.ToolResultContent | undefined,
  isError = false,
): ToolOutcome {
  return { content, isError, structured: undefined, settledAtMs: 1_700_000_002_000 };
}

function sendOf(item: conversationv1.AgentActivity["item"] | undefined): conversationv1.AgentSendUserFile {
  expect(item?.case).toBe("sendUserFile");
  return item?.value as conversationv1.AgentSendUserFile;
}

function startOf(call: PendingCall): conversationv1.AgentSendUserFileStart {
  const send = sendOf(sendUserFileConverter.start(call));
  expect(send.result.case).toBe("start");
  return send.result.value as conversationv1.AgentSendUserFileStart;
}

function successOf(outcome: ToolOutcome): conversationv1.AgentSendUserFileSuccess {
  const send = sendOf(sendUserFileConverter.settle(CALL, outcome));
  expect(send.result.case).toBe("success");
  return send.result.value as conversationv1.AgentSendUserFileSuccess;
}

describe("sendUserFileConverter kind and arms", () => {
  it("declares the send_user_file kind", () => {
    // Arrange, Act, Assert.
    expect(sendUserFileConverter.kind).toBe("send_user_file");
  });

  it("carries NO progress, because AgentSendUserFile declares no such arm", () => {
    // Arrange, Act, Assert.
    expect(sendUserFileConverter.carriesProgress).toBe(false);
  });
});

describe("sendUserFileConverter.start", () => {
  it("carries the files in the call's order and its caption", () => {
    // Arrange, Act.
    const request = startOf(CALL).request;

    // Assert.
    expect(request?.files).toEqual(["/tmp/report.md", "/tmp/plot.png"]);
    expect(request?.caption).toBe("The report and its plot");
  });

  it("stamps the instant the call was issued", () => {
    // Arrange, Act, Assert.
    expect(startOf(CALL).startedAt?.atMs).toBe(1_700_000_000_000n);
  });

  it("leaves the caption unset when the call gave none", () => {
    // Arrange.
    const call = { ...CALL, input: { files: ["/tmp/report.md"] } };

    // Act, Assert.
    expect(startOf(call).request?.caption).toBeUndefined();
  });

  it("leaves the caption unset when the call gave an empty one", () => {
    // Arrange.
    const call = { ...CALL, input: { files: ["/tmp/report.md"], caption: "" } };

    // Act, Assert.
    expect(startOf(call).request?.caption).toBeUndefined();
  });

  it("drops a files entry that is not a path", () => {
    // Arrange.
    const call = { ...CALL, input: { files: ["/tmp/report.md", 7, null] } };

    // Act, Assert.
    expect(startOf(call).request?.files).toEqual(["/tmp/report.md"]);
  });

  it("carries no files when the call named none", () => {
    // Arrange.
    const call = { ...CALL, input: { caption: "nothing" } };

    // Act, Assert.
    expect(startOf(call).request?.files).toEqual([]);
  });
});

describe("sendUserFileConverter.settle", () => {
  it("carries the delivery's sentence verbatim as a success", () => {
    // Arrange, Act, Assert.
    expect(successOf(outcomeWith(toolResultText(DELIVERED))).returnedText).toBe(DELIVERED);
  });

  it("restates the request on the success", () => {
    // Arrange, Act.
    const request = successOf(outcomeWith(toolResultText(DELIVERED))).request;

    // Assert.
    expect(request?.files).toEqual(["/tmp/report.md", "/tmp/plot.png"]);
    expect(request?.caption).toBe("The report and its plot");
  });

  it("leaves the returned text unset when the vendor returned no content", () => {
    // Arrange, Act, Assert.
    expect(successOf(outcomeWith(undefined)).returnedText).toBeUndefined();
  });

  it("states the settle instant with the call's start restated", () => {
    // Arrange, Act.
    const settled = successOf(outcomeWith(toolResultText(DELIVERED))).settledAt;

    // Assert.
    expect(settled?.atMs).toBe(1_700_000_002_000n);
    expect(settled?.startedAt?.atMs).toBe(1_700_000_000_000n);
  });

  it("answers a vendor error with the failure arm carrying what the tool said and the request", () => {
    // Arrange.
    const outcome = outcomeWith(toolResultText("the file does not exist"), true);

    // Act.
    const send = sendOf(sendUserFileConverter.settle(CALL, outcome));

    // Assert.
    expect(send.result.case).toBe("failure");
    const failure = send.result.value as conversationv1.AgentSendUserFileFailure;
    expect(failure.error?.content?.blocks[0]?.block.value).toMatchObject({ text: "the file does not exist" });
    expect(failure.request?.files).toEqual(["/tmp/report.md", "/tmp/plot.png"]);
  });
});
