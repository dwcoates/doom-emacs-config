import { readdirSync, readFileSync, statSync, writeFileSync } from "node:fs";
import path from "node:path";
import { describe, expect, it } from "vitest";
import { rewriteTranscript, sessionDirOf } from "../../src/engine/transcript-rewrite.js";
import { testTempDir } from "../temp-dir.js";

function file(text: string): string {
  const made = path.join(testTempDir("shim-rewrite-"), "s.jsonl");
  writeFileSync(made, text, { mode: 0o600 });
  return made;
}

describe("rewriteTranscript", () => {
  it("replaces the text under the file's own mode, leaving no staged file", () => {
    // Arrange.
    const made = file("old");

    // Act.
    const changes = rewriteTranscript(made, () => ({ text: "new", changes: ["one"] }));

    // Assert.
    expect([changes, readFileSync(made, "utf8"), statSync(made).mode & 0o777, readdirSync(path.dirname(made))]).toEqual([
      ["one"],
      "new",
      0o600,
      ["s.jsonl"],
    ]);
  });

  it("does not write a file the edit changed nothing in", () => {
    // Arrange.
    const made = file("old");
    const inode = statSync(made).ino;

    // Act.
    const changes = rewriteTranscript(made, () => ({ text: "ignored", changes: [] }));

    // Assert.
    expect([changes, readFileSync(made, "utf8"), statSync(made).ino]).toEqual([[], "old", inode]);
  });
});

describe("sessionDirOf", () => {
  it("is the transcript's path without its extension", () => {
    expect(sessionDirOf("/root/projects/p/abc.jsonl")).toBe("/root/projects/p/abc");
  });
});
