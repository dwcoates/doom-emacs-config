/**
 * Zettel's home directory. Every assertion is made against
 * `proto/vocab/home.json`, the contract the other runtimes' resolvers are
 * asserted against too.
 */
import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";

import { HOME_ENV, STATE_ENV, zettelHome, zettelStateDir } from "../../../logging/ts/home.js";

interface Case {
  name: string;
  platform: string;
  env: string;
  user_home: string;
  home?: string;
  refused?: boolean;
}

const contract = JSON.parse(
  readFileSync(fileURLToPath(new URL("../../../../proto/vocab/home.json", import.meta.url)), "utf8"),
) as { home_env: string; state_env: string; state_dir: string; cases: Case[] };

describe("zettelHome", () => {
  it("is named by the contract's environment variables", () => {
    expect([HOME_ENV, STATE_ENV]).toEqual([contract.home_env, contract.state_env]);
  });

  it.each(contract.cases.filter((c) => !c.refused))("$name", (c) => {
    // Act
    const got = zettelHome({ [HOME_ENV]: c.env }, c.platform, c.user_home);

    // Assert
    expect(got).toBe(c.home);
  });

  it.each(contract.cases.filter((c) => c.refused))("$name", (c) => {
    // Act
    const act = () => zettelHome({ [HOME_ENV]: c.env }, c.platform, c.user_home);

    // Assert
    expect(act).toThrow(/^home: /);
  });
});

describe("zettelStateDir", () => {
  it("is in the home when nothing names it", () => {
    expect(zettelStateDir({ [HOME_ENV]: "/h" }, "darwin", "/home/u")).toBe(`/h/${contract.state_dir}`);
  });

  it("is the one the environment names", () => {
    expect(zettelStateDir({ [HOME_ENV]: "/h", [STATE_ENV]: "/s" }, "darwin", "/home/u")).toBe("/s");
  });

  it("is refused when the environment names a relative one", () => {
    expect(() => zettelStateDir({ [STATE_ENV]: "s" }, "darwin", "/home/u")).toThrow(/not an absolute path/);
  });
});
