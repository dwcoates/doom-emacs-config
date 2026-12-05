/**
 * THE REPOSITORY VIEW'S `sections` HAS ONE READER: `mid-deploy.ts`'s
 * `incumbentSections`, which reads it for presence alone. The spaces build
 * draws only `spaces`; `sections` is the shape the build before spaces reads,
 * filled for it through a handover (docs/protobuf-design/2026-12-05-space-on-the-wire.md,
 * entry 8). The sources are read for any other reader.
 */
import { join } from "node:path";
import { describe, expect, it } from "vitest";
import { codeUnder } from "../files-under.js";

/** Every `.ts` source under DIR as code, with its path relative to DIR. */
function sources(dir: string): Array<{ file: string; code: string }> {
  return [...codeUnder(dir)].map(([file, code]) => ({ file, code }));
}

describe("the repository view's sections", () => {
  const src = join(__dirname, "..", "..", "src");

  it("are read by no sidebar source but mid-deploy.ts", () => {
    const offenders = sources(join(src, "sidebar"))
      .filter(({ file }) => file !== "mid-deploy.ts")
      .filter(({ code }) => /\.sections\b/.test(code))
      .map(({ file }) => file);
    expect(offenders).toEqual([]);
  });

  it("are read off a repository view by no other webapp source", () => {
    const offenders = sources(src)
      .filter(({ file }) => file !== join("sidebar", "mid-deploy.ts"))
      .filter(({ code }) => /\brepository\??\.sections\b|RosterRepoSection\b/.test(code))
      .map(({ file }) => file);
    expect(offenders).toEqual([]);
  });

  it("are read in mid-deploy.ts for their count alone", () => {
    const code = sources(join(src, "sidebar")).find(({ file }) => file === "mid-deploy.ts")?.code ?? "";
    expect(code.match(/\.sections\b[^;]*/g)).toEqual([".sections.length"]);
  });
});
