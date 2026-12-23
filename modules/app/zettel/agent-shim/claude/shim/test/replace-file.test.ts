import { chmodSync, readdirSync, readFileSync, statSync, writeFileSync } from "node:fs";
import path from "node:path";
import { describe, expect, it } from "vitest";
import { replaceFile } from "../src/replace-file.js";
import { testTempDir } from "./temp-dir.js";

function file(): string {
  const made = path.join(testTempDir("shim-replace-"), "f");
  writeFileSync(made, "old");
  return made;
}

describe("replaceFile", () => {
  it("replaces the content, leaving no staged file", () => {
    const made = file();

    replaceFile(made, "new");

    expect([readFileSync(made, "utf8"), readdirSync(path.dirname(made))]).toEqual(["new", ["f"]]);
  });

  it("creates a file that is not there under the asked mode", () => {
    const made = path.join(path.dirname(file()), "g");

    replaceFile(made, "new", { mode: 0o600 });

    expect(statSync(made).mode & 0o777).toBe(0o600);
  });

  it("hands the staged file to the caller before it takes the file's place", () => {
    const made = file();
    let seen: string[] = [];

    replaceFile(made, "new", { beforeRename: (staged) => (seen = [readFileSync(staged, "utf8"), readFileSync(made, "utf8")]) });

    expect(seen).toEqual(["new", "old"]);
  });

  it("throws and leaves the file as it was when nothing can be staged", () => {
    const made = file();
    chmodSync(path.dirname(made), 0o500);

    try {
      expect(() => replaceFile(made, "new")).toThrow(/EACCES/);
      expect(readFileSync(made, "utf8")).toBe("old");
    } finally {
      chmodSync(path.dirname(made), 0o700);
    }
  });

  it("is the only stage-and-rename replacement among its callers", () => {
    const callers = ["trust.ts", "sdk/held-child.ts", "engine/identity.ts", "engine/carry.ts", "engine/transcript-rewrite.ts"];

    const handRolled = callers.filter((name) => {
      const source = readFileSync(new URL(`../src/${name}`, import.meta.url), "utf8");
      return !source.includes("replaceFile(") || source.includes("renameSync(");
    });

    expect(handRolled).toEqual([]);
  });
});
