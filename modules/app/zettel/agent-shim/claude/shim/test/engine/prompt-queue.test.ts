import { describe, expect, it } from "vitest";
import { PromptQueue } from "../../src/engine/prompt-queue.js";
import type { SdkUserMessage } from "../../src/sdk/types.js";

const PROMPT = { type: "user" } as unknown as SdkUserMessage;

describe("the prompts a query has not taken", () => {
  it("are none in a new queue", () => {
    expect(new PromptQueue().pending).toBe(0);
  });

  it("count each prompt pushed ahead of the query", () => {
    const queue = new PromptQueue();
    queue.push(PROMPT);
    queue.push(PROMPT);
    expect(queue.pending).toBe(2);
  });

  it("no longer count one the query took", async () => {
    const queue = new PromptQueue();
    queue.push(PROMPT);
    await queue[Symbol.asyncIterator]().next();
    expect(queue.pending).toBe(0);
  });

  it("count none that a waiting query takes at once", async () => {
    const queue = new PromptQueue();
    const taken = queue[Symbol.asyncIterator]().next();
    queue.push(PROMPT);
    expect(queue.pending).toBe(0);
    await taken;
  });
});
