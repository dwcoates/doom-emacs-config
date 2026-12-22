#!/usr/bin/env node
// rename.mjs — the Zettel rename, as a rerunnable transform over a git tree.
//
// Usage: rename.mjs PASS [--root DIR] [--check]
//   PASS is the name of a pass below. The transform rewrites every tracked
//   text file's contents, then moves every tracked path whose name the pass
//   renames (`git mv`). A second run changes nothing.
//   --check changes nothing: it prints each file and path the pass would
//   change and exits 1 when there is any, 0 when the tree is already renamed.
//
// The plan is docs/investigations/2026-12-22-zettel-three-phase-plan.md.
//
// PASS `learn`: the knowledge graph feature, today called zettel, becomes
// Learn, so that "zettel" names only the product. What keeps the name:
//   - the app (Zettel.app, the launcher, "Zettel" in prose about banners,
//     permissions and the app itself) and zettel-emacs;
//   - the user's data directory (~/zettel, the "zettel home" repository).
// Everything else that says zettel is the feature, and is renamed.

import { execFileSync } from "node:child_process";
import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";

// fail ends the run on a condition the tool cannot carry on from.
function fail(message) {
  process.stderr.write(`rename: ${message}\n`);
  process.exit(2);
}

// matchCase gives REPLACEMENT the case shape of MATCHED: all caps, capitalized
// or lower.
export function matchCase(matched, replacement) {
  if (matched === matched.toUpperCase()) return replacement.toUpperCase();
  if (matched[0] === matched[0].toUpperCase()) return replacement[0].toUpperCase() + replacement.slice(1);
  return replacement;
}

// The hyphen-and-underscore token around an occurrence: `agent-repl-zettel-x`
// is one token, so a rule can judge the whole name.
const TOKEN_CHAR = /[A-Za-z0-9_-]/;

function tokenAround(line, start, end) {
  let from = start;
  while (from > 0 && TOKEN_CHAR.test(line[from - 1])) from--;
  let to = end;
  while (to < line.length && TOKEN_CHAR.test(line[to])) to++;
  return { token: line.slice(from, to), from, to };
}

// ---- pass: learn ----------------------------------------------------------

// Paths the learn pass never touches: the launcher is the app's own code,
// investigations and changelogs are history, and generated bindings are
// regenerated from the renamed sources.
const LEARN_PROTECTED_PATHS = [
  /(^|\/)launcher\//,
  /launcher[^/]*$/i,
  /(^|\/)docs\/investigations\//,
  /CHANGELOG/,
  /(^|\/)docs\/LEAD-NOTES\.md$/,
  /(^|\/)docs\/protobuf-design\/2026-11-16-zettel-deploy-check-labels\.md$/,
  /(^|\/)docs\/protobuf-design\/zettel-phase1\.md$/,
  /(^|\/)proto\/gen\//,
  /(^|\/)scripts\/rename\//,
];

// Whole names that keep "zettel": the app's, zettel-emacs', and the user's
// data directory's.
const LEARN_KEPT_TOKENS = [
  /zettel[-_]?emacs/i,
  /^Zettelkasten$/,
  /zettelAppName|zettelBundleID|zettel-bundle|zettel-launcher|ZettelLauncher|ZettelIcon|ZettelProto|ZettelTests/,
  /^zettel-(extraction|install|workspace|learn|paths)/,
  /zettel-directory$/,
  /zettel[-_]?home/i,
  /RepositoryKindZettel/,
];

// A line about the app: a bare "Zettel" on it is the product, not the feature.
const LEARN_APP_LINE = new RegExp(
  [
    "Zettel Emacs", "Zettel\\.app", "Zettel's", "Zettel launcher", "Zettel app", "Zettel Workspace", "Zettel Learn",
    "\"Zettel[ \"<]", "second Zettel", "Sources/Zettel", "MacOS/Zettel", "allow Zettel", "Slack or Zettel",
    "Focus", "[Nn]otif", "banner", "Accessibility", "signed", "[Ll]auncher", "the app\\b", "bundle",
    "applications", "product", "Monitor", "subsystem",
  ].join("|"),
);

// A line about the app's own command, `zettel --check-notifications` and the
// like, which the launcher installs.
const LEARN_APP_COMMAND_LINE = /app_permission|--(check|request)-(notifications|accessibility)/;

// learnKeeps reports whether the occurrence of "zettel" at [start, end) of
// LINE keeps its name.
function learnKeeps(line, start, end) {
  const { token, from, to } = tokenAround(line, start, end);
  if (LEARN_KEPT_TOKENS.some((kept) => kept.test(token))) return true;
  const bare = token.length === end - start;
  if (!bare) return false;
  const before = line.slice(0, from);
  const after = line.slice(to);
  const matched = line.slice(start, end);
  // The graph database's file is the feature's, wherever it lives.
  if (after.startsWith(".db")) return false;
  // The user's data directory, the app's own files and its bundle id.
  if (/(~|\$HOME|\$\{HOME\})\/$/.test(before)) return true;
  if (/(Sources|MacOS)\/$/.test(before) || before.endsWith("app.")) return true;
  if (after.startsWith(".app") || after.startsWith(" Emacs")) return true;
  if (/^ home\b/i.test(after) || after.startsWith("/threads")) return true;
  // The stored repository kind is the data directory's, and is persisted.
  if (line.includes("RepositoryKind")) return true;
  if (matched === "Zettel") {
    // A member or a type in code is the feature's service, never the app.
    if (/[.*&]$|\[\]$/.test(before)) return false;
    return LEARN_APP_LINE.test(line);
  }
  if (matched === "zettel") {
    if (LEARN_APP_COMMAND_LINE.test(line)) return true;
    // The repository kind as SQL stores it, in the registry's own schema.
    if (before.endsWith("'") && after.startsWith("'") && /\bkind\b/.test(line)) return true;
    // `"zettel"` joined to the home directory names the data directory.
    if (/[hH]ome\w*\)?,\s*"$/.test(before) && after.startsWith('"')) return true;
  }
  return false;
}

export function learnLine(line) {
  return line.replace(/zettel/gi, (matched, offset) =>
    learnKeeps(line, offset, offset + matched.length) ? matched : matchCase(matched, "learn"),
  );
}

// learnPath renames a path by the same rule as a line of text.
export function learnPath(path) {
  return learnLine(path);
}

export const PASSES = {
  learn: { protectedPaths: LEARN_PROTECTED_PATHS, line: learnLine, path: learnPath },
};

// ---- the transform ----------------------------------------------------------

function git(root, args) {
  return execFileSync("git", ["-C", root, ...args], { encoding: "utf8", maxBuffer: 1 << 30 });
}

function trackedFiles(root) {
  return git(root, ["ls-files", "-z"]).split("\0").filter(Boolean);
}

// transformText applies a pass's line rule to a file's text, line by line.
export function transformText(pass, text) {
  return text.split("\n").map((line) => pass.line(line)).join("\n");
}

function isProtected(pass, path) {
  return pass.protectedPaths.some((guard) => guard.test(path));
}

// gitTree is the tree boundary of a real run: the tracked files are git's,
// and a path moves with `git mv`.
function gitTree(root) {
  return {
    files: () => trackedFiles(root),
    move: (from, to) => {
      // git mv does not make a destination's missing directories.
      mkdirSync(dirname(join(root, to)), { recursive: true });
      git(root, ["mv", from, to]);
    },
  };
}

// run applies PASS to the tree at ROOT, or with CHECK only lists what it
// would change. TREE names the files and moves a path (gitTree in a real
// run). It answers the changed files and moved paths.
export function run(passName, root, check, tree = gitTree(root)) {
  const pass = PASSES[passName];
  if (!pass) fail(`unknown pass ${JSON.stringify(passName)} (the passes are ${Object.keys(PASSES).join(", ")})`);
  const changed = [];
  const moved = [];
  for (const path of tree.files()) {
    if (isProtected(pass, path)) continue;
    const full = join(root, path);
    let bytes;
    try {
      bytes = readFileSync(full);
    } catch (cause) {
      // A tracked path with no file is a submodule or a deleted file not yet
      // committed; neither has text to rename.
      if (cause.code === "ENOENT" || cause.code === "EISDIR") continue;
      fail(`reading ${path} failed: ${cause.message}`);
    }
    if (!bytes.includes(0)) {
      const text = bytes.toString("utf8");
      const renamed = transformText(pass, text);
      if (renamed !== text) {
        changed.push(path);
        if (!check) writeFileSync(full, renamed);
      }
    }
    const target = pass.path(path);
    if (target !== path) moved.push([path, target]);
  }
  if (!check) {
    for (const [from, to] of moved) tree.move(from, to);
  }
  return { changed, moved };
}

function main(argv) {
  const args = argv.slice(2);
  let root = process.cwd();
  let check = false;
  const positional = [];
  for (let i = 0; i < args.length; i++) {
    if (args[i] === "--root") root = args[++i] ?? fail("--root needs a directory");
    else if (args[i] === "--check") check = true;
    else positional.push(args[i]);
  }
  if (positional.length !== 1) fail("usage: rename.mjs PASS [--root DIR] [--check]");
  const { changed, moved } = run(positional[0], root, check);
  for (const path of changed) process.stdout.write(`text ${path}\n`);
  for (const [from, to] of moved) process.stdout.write(`path ${from} -> ${to}\n`);
  process.stderr.write(`rename: pass ${positional[0]}: ${changed.length} files, ${moved.length} paths${check ? " would change" : " changed"}\n`);
  if (check && (changed.length > 0 || moved.length > 0)) process.exit(1);
}

if (import.meta.url === `file://${process.argv[1]}`) main(process.argv);
