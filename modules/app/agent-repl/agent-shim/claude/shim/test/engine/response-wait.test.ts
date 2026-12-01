import { describe, expect, it } from "vitest";
import { ResponseWait, requestEdgeOf } from "../../src/engine/response-wait.js";
import type { SdkMessage } from "../../src/sdk/types.js";

/** The first event of a streamed response; PARENT names a subagent's spawning call. */
function messageStart(parent: string | null = null): SdkMessage {
  return { type: "stream_event", uuid: "u", session_id: "s", parent_tool_use_id: parent, event: { type: "message_start" } } as never;
}

/** A later event of a streamed response. */
function contentDelta(): SdkMessage {
  return {
    type: "stream_event",
    uuid: "u",
    session_id: "s",
    parent_tool_use_id: null,
    event: { type: "content_block_delta" },
  } as never;
}

/** The tool results the vendor sends back; PARENT names a subagent's spawning call. */
function toolResults(parent: string | null = null): SdkMessage {
  return {
    type: "user",
    uuid: "u",
    session_id: "s",
    parent_tool_use_id: parent,
    message: { role: "user", content: [{ type: "tool_result", tool_use_id: "toolu_1", content: "ok" }] },
  } as never;
}

/** A user message carrying no tool result. */
function plainUser(): SdkMessage {
  return {
    type: "user",
    uuid: "u",
    session_id: "s",
    parent_tool_use_id: null,
    message: { role: "user", content: [{ type: "text", text: "hi" }] },
  } as never;
}

/** A tracker and every level it published, as `turn:awaiting|answered`. */
function tracked(): { wait: ResponseWait; published: string[] } {
  const published: string[] = [];
  const wait = new ResponseWait((turn, awaiting) => published.push(`${turn}:${awaiting ? "awaiting" : "answered"}`));
  return { wait, published };
}

describe("requestEdgeOf", () => {
  it.each([
    ["the main agent's message_start", messageStart(), "answered"],
    ["the main agent's tool results", toolResults(), "resent"],
    ["a subagent's message_start", messageStart("toolu_spawn"), undefined],
    ["a subagent's tool results", toolResults("toolu_spawn"), undefined],
    ["a later stream event", contentDelta(), undefined],
    ["a user message with no tool result", plainUser(), undefined],
  ])("reads %s", (_label, message, want) => {
    // Act
    const edge = requestEdgeOf(message);

    // Assert
    expect(edge).toBe(want);
  });
});

describe("ResponseWait", () => {
  it("publishes awaiting when a turn's prompt is sent", () => {
    // Arrange
    const { wait, published } = tracked();

    // Act
    wait.promptSent("t1");

    // Assert
    expect(published).toEqual(["t1:awaiting"]);
  });

  it("publishes answered at the turn's first message_start", () => {
    // Arrange
    const { wait, published } = tracked();
    wait.promptSent("t1");

    // Act
    wait.heard("t1", messageStart());

    // Assert
    expect(published).toEqual(["t1:awaiting", "t1:answered"]);
  });

  it("publishes awaiting again when tool results go back, and answered at the next response", () => {
    // Arrange
    const { wait, published } = tracked();
    wait.promptSent("t1");
    wait.heard("t1", messageStart());

    // Act
    wait.heard("t1", toolResults());
    wait.heard("t1", messageStart());

    // Assert
    expect(published).toEqual(["t1:awaiting", "t1:answered", "t1:awaiting", "t1:answered"]);
  });

  it("publishes nothing for a message that marks no edge", () => {
    // Arrange
    const { wait, published } = tracked();
    wait.promptSent("t1");

    // Act
    wait.heard("t1", contentDelta());
    wait.heard("t1", messageStart("toolu_spawn"));

    // Assert
    expect(published).toEqual(["t1:awaiting"]);
  });

  it("publishes nothing for a prompt sent into a turn already running", () => {
    // Arrange
    const { wait, published } = tracked();
    wait.promptSent("t1");
    wait.heard("t1", messageStart());

    // Act
    wait.promptSent("t1");

    // Assert
    expect(published).toEqual(["t1:awaiting", "t1:answered"]);
  });

  it("publishes answered for a turn the vendor started, whose prompt the shim never sent", () => {
    // Arrange
    const { wait, published } = tracked();

    // Act
    wait.heard("vendor-turn", messageStart());

    // Assert
    expect(published).toEqual(["vendor-turn:answered"]);
  });

  it("starts the next turn's wait afresh once a turn ended", () => {
    // Arrange
    const { wait, published } = tracked();
    wait.promptSent("t1");
    wait.heard("t1", messageStart());
    wait.turnEnded();

    // Act
    wait.promptSent("t2");

    // Assert
    expect(published).toEqual(["t1:awaiting", "t1:answered", "t2:awaiting"]);
  });

  it("states the same turn's wait again after its end, when the same turn id is sent again", () => {
    // Arrange
    const { wait, published } = tracked();
    wait.promptSent("t1");
    wait.turnEnded();

    // Act
    wait.promptSent("t1");

    // Assert
    expect(published).toEqual(["t1:awaiting", "t1:awaiting"]);
  });
});
