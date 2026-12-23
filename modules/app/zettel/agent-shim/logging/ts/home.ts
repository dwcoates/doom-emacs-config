/**
 * Where Zettel keeps everything it installs or stores: TypeScript's one
 * resolver of `proto/vocab/home.json`'s contract, which every other runtime's
 * resolver is asserted against too.
 */
import os from "node:os";
import { isAbsolute, join, normalize } from "node:path";

/** Names the home directory, overriding the platform's default. */
export const HOME_ENV = "ZETTEL_HOME";
/** Names the state directory, overriding the home's own. */
export const STATE_ENV = "ZETTEL_STATE_DIR";

const STATE_DIR = "state";

const DEFAULTS: Readonly<Record<string, string>> = {
  darwin: "Library/Application Support/Zettel",
  linux: ".local/share/zettel",
};

type Environment = Readonly<Record<string, string | undefined>>;

function absolute(name: string, path: string): string {
  if (!isAbsolute(path)) throw new Error(`home: ${name} is "${path}", which is not an absolute path`);
  const clean = normalize(path);
  return clean.length > 1 && clean.endsWith("/") ? clean.slice(0, -1) : clean;
}

/** The home of a user whose home directory is `userHome`, on `platform`. */
export function zettelHome(env: Environment, platform: string, userHome: string): string {
  const named = env[HOME_ENV];
  if (named) return absolute(HOME_ENV, named);
  const under = DEFAULTS[platform];
  if (under === undefined) throw new Error(`home: Zettel has no default home on ${platform}; set ${HOME_ENV}`);
  if (!isAbsolute(userHome)) {
    throw new Error(`home: the user's home directory "${userHome}" is no absolute path to put Zettel's under; set HOME or ${HOME_ENV}`);
  }
  return join(userHome, under);
}

/** A path in this process's own home. */
export function inZettelHome(...elements: string[]): string {
  return join(zettelHome(process.env, process.platform, os.homedir()), ...elements);
}

/** The daemon's state directory. */
export function zettelStateDir(env: Environment, platform: string, userHome: string): string {
  const named = env[STATE_ENV];
  return named ? absolute(STATE_ENV, named) : join(zettelHome(env, platform, userHome), STATE_DIR);
}
