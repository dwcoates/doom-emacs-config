/**
 * THE SECTION MENU'S ABSENCE HAS ONE READER: `mid-deploy.ts`'s
 * `incumbentRoster`. A roster with no `WorkspaceRoster.section_menu` comes
 * from a daemon of an earlier build, still serving mid-deploy; every other
 * reader of the menu runs only once that predicate has said the roster is
 * this build's. The old roster shape, `RosterRepositoryView.sections`, is
 * retired and read by no source. The sources are read for any other reader.
 */
import { join } from "node:path";
import { describe, expect, it } from "vitest";
import { codeUnder } from "../files-under.js";

/** Every `.ts` source under DIR as code, with its path relative to DIR. */
function sources(dir: string): Array<{ file: string; code: string }> {
  return [...codeUnder(dir)].map(([file, code]) => ({ file, code }));
}

const src = join(__dirname, "..", "..", "src");

describe("the section menu's absence", () => {
  /** A test of the menu's absence: compared to undefined or null, negated, or defaulted. */
  const absence =
    /\bsectionMenu\s*(?:[!=]==?\s*(?:undefined|null)|\?\?|\?\.)|!\s*[\w.]*\.sectionMenu\b|(?:undefined|null)\s*[!=]==?\s*[\w.]*\.sectionMenu\b/;

  it("is read by no webapp source but mid-deploy.ts", () => {
    const offenders = sources(src)
      .filter(({ file }) => file !== join("sidebar", "mid-deploy.ts"))
      .filter(({ code }) => absence.test(code))
      .map(({ file }) => file);
    expect(offenders).toEqual([]);
  });

  it("is read in mid-deploy.ts by its one predicate", () => {
    const code = sources(join(src, "sidebar")).find(({ file }) => file === "mid-deploy.ts")?.code ?? "";
    expect(code.match(/\bsectionMenu\b[^;]*/g)).toEqual(["sectionMenu === undefined"]);
  });
});

describe("the retired repository sections", () => {
  it("are read off a repository view by no webapp source", () => {
    const offenders = sources(src)
      .filter(({ code }) => /\brepository\??\.sections\b|RosterRepoSection\b/.test(code))
      .map(({ file }) => file);
    expect(offenders).toEqual([]);
  });

  it("are read by no sidebar source", () => {
    const offenders = sources(join(src, "sidebar"))
      .filter(({ code }) => /\.sections\b/.test(code))
      .map(({ file }) => file);
    expect(offenders).toEqual([]);
  });
});
