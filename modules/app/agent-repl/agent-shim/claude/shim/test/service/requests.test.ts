import { readdirSync, readFileSync, statSync } from "node:fs";
import { join } from "node:path";
import { describe, expect, it } from "vitest";
import { profileFromProto } from "../../src/engine/profile.js";
import { validateSessionProfile } from "../../src/service/validate/requests.js";
import { agentProfile } from "./requests.js";

/** Every .ts file under DIR, recursively. */
function tsFiles(dir: string): string[] {
  return readdirSync(dir).flatMap((name) => {
    const path = join(dir, name);
    if (statSync(path).isDirectory()) return tsFiles(path);
    return path.endsWith(".ts") ? [path] : [];
  });
}

describe("agentProfile", () => {
  it("is a profile validation accepts", () => {
    // Arrange, Act, Assert.
    expect(() => validateSessionProfile(agentProfile(), "profile")).not.toThrow();
  });

  it("is a linked workspace landing through the queue, offering no agent-repl tool", () => {
    // Arrange, Act.
    const got = profileFromProto(agentProfile());

    // Assert.
    expect(got).toEqual({ kind: "agent", standing: { kind: "linked_workspace" }, landing: "through_queue", tools: { chessBoard: false } });
  });

  it("is the one spelling of that profile in the shim's tests", () => {
    // Arrange: the profile as a suite would spell it by hand.
    const handSpelled = /standing: \{ kind: \{ case: "linkedWorkspace", value: \{\} \} \}, landing: \{ landing: \{ case: "throughQueue", value: \{\} \} \}, tools: \{\} \}/;
    const testDir = join(import.meta.dirname, "..");

    // Act.
    const spelled = tsFiles(testDir).filter((path) => handSpelled.test(readFileSync(path, "utf8")));

    // Assert.
    expect(spelled).toEqual([]);
  });
});
