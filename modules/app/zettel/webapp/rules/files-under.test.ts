/**
 * THE SHARED RECURSIVE FILE WALK (`rules/files-under.ts`), AND THE PROOF EVERY
 * SCAN USES IT.
 */
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, relative } from "node:path";
import { fileURLToPath } from "node:url";
import { afterEach, beforeEach, describe, expect, it } from "vitest";
import { codeUnder, filesUnder, sourceNamesIn, testCodeFiles, webappRoot } from "./files-under.js";
import { codeOf } from "../test/source-text.js";

const here = dirname(fileURLToPath(import.meta.url));

describe("filesUnder", () => {
  let root = "";

  beforeEach(() => {
    root = mkdtempSync(join(tmpdir(), "files-under-"));
    mkdirSync(join(root, "b", "deep"), { recursive: true });
    for (const file of ["a.ts", "a.html", "b/c.ts", "b/deep/d.ts", "b/deep/e.css", "b/view.tsx", "z.ts"]) writeFileSync(join(root, file), "");
  });

  afterEach(() => {
    rmSync(root, { recursive: true, force: true });
  });

  it.each([
    { name: "keeps .ts and .tsx sources by default, at every depth, in walk order", suffixes: undefined, want: ["a.ts", "b/c.ts", "b/deep/d.ts", "b/view.tsx", "z.ts"] },
    { name: "keeps a file ending with any of several suffixes", suffixes: [".ts", ".html"], want: ["a.html", "a.ts", "b/c.ts", "b/deep/d.ts", "z.ts"] },
    { name: "keeps nothing when no file ends with the suffix", suffixes: [".json"], want: [] },
  ])("$name", ({ suffixes, want }) => {
    // Arrange / Act
    const files = filesUnder(root, suffixes).map((file) => relative(root, file));
    // Assert
    expect(files).toEqual(want);
  });

  it("answers full paths under the directory", () => {
    // Arrange / Act
    const files = filesUnder(join(root, "b"));
    // Assert
    expect(files).toEqual([join(root, "b", "c.ts"), join(root, "b", "deep", "d.ts"), join(root, "b", "view.tsx")]);
  });

  it("throws when the directory does not exist", () => {
    // Arrange / Act / Assert
    expect(() => filesUnder(join(root, "missing"))).toThrow(/ENOENT/);
  });
});

describe("codeUnder", () => {
  let root = "";

  beforeEach(() => {
    root = mkdtempSync(join(tmpdir(), "code-under-"));
    mkdirSync(join(root, "b"), { recursive: true });
    writeFileSync(join(root, "a.ts"), "/* a block */\n// a line\nconst a = 1; // kept\n");
    writeFileSync(join(root, "b", "c.ts"), "export const c = 2;\n");
    writeFileSync(join(root, "b", "d.css"), "/* not a source */");
    writeFileSync(join(root, "e.tsx"), "export const e = () => (\n  <p>\n    {/* a JSX comment */}\n    {\n      // a line in a JSX expression\n    }\n  </p>\n);\n");
  });

  afterEach(() => {
    rmSync(root, { recursive: true, force: true });
  });

  it("keys every .ts and .tsx source by its path under the directory, in walk order", () => {
    expect([...codeUnder(root).keys()]).toEqual(["a.ts", join("b", "c.ts"), "e.tsx"]);
  });

  it("strips a TSX source's JSX and expression comments", () => {
    expect(codeUnder(root).get("e.tsx")).not.toContain("JSX");
  });

  it("answers each file as code, its comments stripped as codeOf strips them", () => {
    expect(codeUnder(root).get("a.ts")).toBe(codeOf(readFileSync(join(root, "a.ts"), "utf8")));
  });

  it("throws when the directory does not exist", () => {
    expect(() => codeUnder(join(root, "missing"))).toThrow(/ENOENT/);
  });
});

describe("sourceNamesIn", () => {
  let root = "";

  beforeEach(() => {
    root = mkdtempSync(join(tmpdir(), "source-names-"));
    mkdirSync(join(root, "deep"));
    for (const file of ["a.ts", "b.tsx", "c.css", "deep/d.ts"]) writeFileSync(join(root, file), "");
  });

  afterEach(() => {
    rmSync(root, { recursive: true, force: true });
  });

  it("names the .ts and .tsx sources directly in the directory", () => {
    expect(sourceNamesIn(root)).toEqual(["a.ts", "b.tsx"]);
  });

  it("throws when the directory does not exist", () => {
    expect(() => sourceNamesIn(join(root, "missing"))).toThrow(/ENOENT/);
  });
});

describe("the call sites", () => {
  it("test no file name for .ts alone", () => {
    // Arrange: a suffix test of .ts alone skips every .tsx source.
    const self = fileURLToPath(import.meta.url);
    // Act
    const narrow = testCodeFiles()
      .filter((file) => file !== self && /endsWith\("\.ts"\)/.test(readFileSync(file, "utf8")))
      .map((file) => relative(webappRoot, file));
    // Assert
    expect(narrow).toEqual([]);
  });

  it("pair every module glob of .ts files with its .tsx glob", () => {
    // Arrange: a glob of .ts alone skips every .tsx source. source-reads.test.ts
    // holds such a glob as a fixture it parses and never runs.
    const owners = new Set([join(here, "source-reads.test.ts"), fileURLToPath(import.meta.url)]);
    const tsGlob = /"(\.\.?\/[^"\n]*\*[^"\n]*)\.ts"/g;
    // Act
    const unpaired = testCodeFiles()
      .filter((file) => !owners.has(file))
      .flatMap((file) => {
        const source = readFileSync(file, "utf8");
        return [...source.matchAll(tsGlob)].filter((m) => !source.includes(`"${m[1]}.tsx"`)).map((m) => `${relative(webappRoot, file)}: ${m[0]}`);
      });
    // Assert
    expect(unpaired).toEqual([]);
  });

  it("read a directory's sources as code only through codeUnder", () => {
    // Arrange: the shape codeUnder replaced, one walk chained to comment-stripped reads.
    const owners = new Set([join(here, "files-under.ts"), fileURLToPath(import.meta.url)]);
    const handRolled = /filesUnder\([^;]*?codeOf\(readFileSync\(/;
    // Act
    const rolled = testCodeFiles()
      .filter((file) => !owners.has(file) && handRolled.test(readFileSync(file, "utf8")))
      .map((file) => relative(webappRoot, file));
    // Assert
    expect(rolled).toEqual([]);
  });

  it("walk a directory recursively only through filesUnder", () => {
    // Arrange: a recursive walk is a directory read that also descends.
    const owners = new Set([join(here, "files-under.ts"), fileURLToPath(import.meta.url)]);
    const descends = /isDirectory\(\)|recursive:\s*true/;
    // Act
    const handRolled = testCodeFiles()
      .filter((file) => !owners.has(file))
      .filter((file) => {
        const source = readFileSync(file, "utf8");
        return /\breaddir(?:Sync)?\(/.test(source) && descends.test(source);
      })
      .map((file) => relative(webappRoot, file));
    // Assert
    expect(handRolled).toEqual([]);
  });
});
