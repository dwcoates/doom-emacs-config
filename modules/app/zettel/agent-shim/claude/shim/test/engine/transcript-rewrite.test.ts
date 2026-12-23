import { chmodSync, existsSync, mkdirSync, readdirSync, readFileSync, statSync, writeFileSync } from "node:fs";
import path from "node:path";
import { describe, expect, it } from "vitest";
import { mirrorTranscript } from "../../src/engine/backup.js";
import { rewriteTranscript, sessionDirOf, type TranscriptEdit } from "../../src/engine/transcript-rewrite.js";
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
    const changes = rewriteTranscript(made, null, () => ({ text: "new", changes: ["one"] }));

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
    const changes = rewriteTranscript(made, null, () => ({ text: "ignored", changes: [] }));

    // Assert.
    expect([changes, readFileSync(made, "utf8"), statSync(made).ino]).toEqual([[], "old", inode]);
  });
});

/** Fill the first empty value, which lengthens the text. */
const fill: TranscriptEdit<string> = (text) =>
  text.includes('""') ? { text: text.replace('""', '"filled"'), changes: ["one"] } : { text, changes: [] };

/** A transcript and its backup, each in a directory of its own. */
function backedUp(transcript: string, held: string): { made: string; backup: string } {
  const made = file(transcript);
  const backup = path.join(path.dirname(made), "backups", "s.jsonl");
  mkdirSync(path.dirname(backup));
  writeFileSync(backup, held);
  return { made, backup };
}

describe("rewriteTranscript, its backup", () => {
  it.each([
    ["the whole old text", 'a\n""\nb\n', 'a\n""\nb\n', 'a\n"filled"\nb\n'],
    ["a prefix ending inside the edited line", 'a\n""\nb\n', 'a\n""', 'a\n"filled"\nb\n'],
    ["a copy an earlier rewrite left behind", 'a\n"filled"\nb\nc\n', 'a\n""\nb\n', 'a\n"filled"\nb\n'],
    ["a copy an interrupted rewrite already edited", 'a\n""\nb\n', 'a\n"filled"\n', 'a\n"filled"\n'],
  ])("brings %s into step", (_name, transcript, held, carried) => {
    // Arrange.
    const { made, backup } = backedUp(transcript, held);

    // Act.
    rewriteTranscript(made, backup, fill);

    // Assert.
    expect(readFileSync(backup, "utf8")).toBe(carried);
  });

  it.each([
    ["nothing to edit in it", "x\n"],
    ["something to edit that still leaves it different", 'x\n""\n'],
  ])("leaves a backup the shim did not diverge, with %s", (_name, held) => {
    const { made, backup } = backedUp('a\n""\n', held);

    rewriteTranscript(made, backup, fill);

    expect(readFileSync(backup, "utf8")).toBe(held);
  });

  it.each([
    ["was in step", 'a\n""\n'],
    ["was left behind", 'a\n""\n'],
  ])("keeps a backup that %s taking the transcript's newer bytes", (name, held) => {
    // Arrange: a rewritten transcript the vendor then appends to.
    const { made, backup } = backedUp(name === "was in step" ? held : 'a\n"filled"\n', held);
    rewriteTranscript(made, backup, fill);
    writeFileSync(made, `${readFileSync(made, "utf8")}next\n`);

    // Act.
    const outcome = mirrorTranscript(made, backup);

    // Assert.
    expect([outcome.kind, readFileSync(backup, "utf8")]).toEqual(["mirrored", 'a\n"filled"\nnext\n']);
  });

  it("creates no backup where there is none", () => {
    const made = file('""');
    const backup = `${made}.backup`;

    rewriteTranscript(made, backup, fill);

    expect(existsSync(backup)).toBe(false);
  });

  it("fails hard and leaves the transcript unedited when the backup cannot be written", () => {
    // Arrange: a backup directory no staged file can be created in.
    const { made, backup } = backedUp('""\n', '""\n');
    chmodSync(path.dirname(backup), 0o500);

    try {
      // Act, assert.
      expect(() => rewriteTranscript(made, backup, fill)).toThrow(/EACCES/);
      expect([readFileSync(made, "utf8"), readFileSync(backup, "utf8")]).toEqual(['""\n', '""\n']);
    } finally {
      chmodSync(path.dirname(backup), 0o700);
    }
  });
});

describe("sessionDirOf", () => {
  it("is the transcript's path without its extension", () => {
    expect(sessionDirOf("/root/projects/p/abc.jsonl")).toBe("/root/projects/p/abc");
  });
});
