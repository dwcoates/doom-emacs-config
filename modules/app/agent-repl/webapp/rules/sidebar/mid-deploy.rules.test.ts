/**
 * THE REPOSITORY VIEW'S `sections` HAS ONE READER: `mid-deploy.ts`'s
 * `incumbentSections`, which reads it for presence alone. The spaces build
 * draws only `spaces`; `sections` is the shape the build before spaces reads,
 * filled for it through a handover (docs/protobuf-design/2026-12-05-space-on-the-wire.md,
 * entry 8). The sources are read for any other reader.
 */
import { readdirSync, readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, expect, it } from "vitest";
import { codeOf } from "../../test/source-text.js";

/** Every `.ts` source under DIR, with its path relative to SRC. */
function sources(src: string, dir = src): Array<{ file: string; code: string }> {
  return readdirSync(dir, { withFileTypes: true }).flatMap((entry) => {
    const at = join(dir, entry.name);
    if (entry.isDirectory()) return sources(src, at);
    if (!entry.name.endsWith(".ts")) return [];
    return [{ file: at.slice(src.length + 1), code: codeOf(readFileSync(at, "utf8")) }];
  });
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
    const code = codeOf(readFileSync(join(src, "sidebar", "mid-deploy.ts"), "utf8"));
    expect(code.match(/\.sections\b[^;]*/g)).toEqual([".sections.length"]);
  });
});
