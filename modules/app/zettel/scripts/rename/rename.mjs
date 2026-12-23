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
//
// PASS `product`: agent-repl becomes Zettel. It runs after `learn`, which
// frees the name. The map, by how the old name is spelled:
//   agent-repld (the command)            -> zettel
//   an elisp name, agent-repl-x          -> zettel-workspace-x
//   agent-repl-zettel-directory          -> zettel-directory
//   agent-repl in prose                  -> Zettel
//   every other agent-repl, agent_repl,
//   agentrepl, agentRepl                 -> zettel
//   AgentRepl, Agent-Repl, Agent REPL    -> Zettel
//   AGENT_REPL, AGENT-REPL               -> ZETTEL
// An elisp name is one an .el file of the tree holds, other than the name of
// a file, a directory, a log file or a recorded capture.

import { execFileSync } from "node:child_process";
import { lstatSync, mkdirSync, readFileSync, readlinkSync, symlinkSync, unlinkSync, writeFileSync } from "node:fs";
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

// ---- pass: product ----------------------------------------------------------

// Paths the product pass never touches: this tool states the old names, and
// generated bindings are regenerated from the renamed sources.
const PRODUCT_PROTECTED_PATHS = [/(^|\/)scripts\/rename\//, /(^|\/)proto\/gen\//];

const OLD_NAME = /agent[-_ ]?repl/gi;
const ELISP_NAME = /agent-repl-[A-Za-z0-9_-]*/g;

// Names shaped like an elisp name that are a log file's or a capture's.
const PRODUCT_NEVER_ELISP = [/^agent-repl-capture-/, /^agent-repl-[0-9a-f]{6,}-/, /^agent-repl-emacs-/, /-(emacs|daemon|shim|webapp|sidecar)-([A-Za-z0-9]*[A-Z0-9][A-Za-z0-9]*)?$/];

// A line that builds or tests an elisp name from the bare prefix.
const PRODUCT_ELISP_PREFIX_LINE = /\bintern\b|:prefix|fboundp|commandp/;

// productContext reads what the pass must know of the whole tree: the elisp
// names, and the names of files and directories, which are never elisp.
export function productContext(files, read) {
  const pathNames = new Set();
  for (const path of files) {
    for (const part of path.split("/")) {
      if (part.startsWith("agent-repl-")) pathNames.add(part.split(".")[0]);
    }
  }
  const elisp = new Set();
  for (const path of files) {
    if (!path.endsWith(".el")) continue;
    const text = read(path);
    if (text === null) continue;
    for (const name of text.match(ELISP_NAME) ?? []) {
      if (pathNames.has(name) || PRODUCT_NEVER_ELISP.some((never) => never.test(name))) continue;
      elisp.add(name);
    }
  }
  return { elisp };
}

// A comment line or a markdown file is prose, where the product is "Zettel".
function isProse(line, path) {
  return path.endsWith(".md") || /^\s*(\/\/|#|;|\*|\/\*|<!--)/.test(line);
}

// readsAsProse answers whether the bare name between BEFORE and AFTER is a
// word of a sentence: a message, a docstring line or a test's title. A name
// alone in its quotes is an identifier, and stays lowercase.
function readsAsProse(before, after) {
  const follows = /[A-Za-z,.:;)] $/.test(before);
  const opens = before === "" || /(^|\s|["'`(>])$/.test(before);
  return (opens && /^('s\b| [a-z]{2,})/.test(after)) || (follows && /^([,;)"'`]|\.($|[\s"'`])|$)/.test(after));
}

function insideBackticks(line, at) {
  let ticks = 0;
  for (let i = 0; i < at; i++) if (line[i] === "`") ticks++;
  return ticks % 2 === 1;
}

// productHyphenated answers what replaces the `agent-repl` that opens TOKEN
// (the whole hyphenated name it begins), given the text around it.
function productHyphenated(token, line, from, to, path, context) {
  const before = line.slice(0, from);
  const after = line.slice(to);
  if (token.startsWith("agent-repl--")) return "zettel-workspace";
  // The elisp's own requirement manifest, which zettel-emacs (the Emacs fork)
  // must not be mistaken for.
  if (token === "agent-repl-emacs") return "zettel-workspace";
  if (token === "agent-repl-") return PRODUCT_ELISP_PREFIX_LINE.test(line) ? "zettel-workspace" : "zettel";
  if (context.elisp.has(token)) return "zettel-workspace";
  if (token === "agent-repl") {
    // The feature, its command and the customization group are elisp names.
    if (path.endsWith(".el") && (before.endsWith("'") || /\((defgroup|defun|after!) $/.test(before) || (/(^|\s)\($/.test(before) && after.startsWith(")")))) return "zettel-workspace";
    const opensWord = before === "" || /[\s(]$/.test(before);
    const closesWord = after === "" || /^([\s,;:)']|\.(\s|$))/.test(after);
    if (isProse(line, path) && opensWord && closesWord && !insideBackticks(line, from)) return "Zettel";
    if (!isProse(line, path) && !/^\s*(- )?[\w-]+: $/.test(before) && readsAsProse(before, after)) return "Zettel";
  }
  return "zettel";
}

// daemonModule renames the daemon's Go module. It was `agent-repld`, which
// the command's own rule would make `zettel`: a prefix of every other
// module's path, so Go would let them import the daemon's internal packages.
// It is `zettel/daemon` instead.
export function daemonModule(line, path) {
  const imported = line.replace(/(^|\\[nt]|[^\w./-])agent-repld(?=\/(?:internal|integration|reposcans)(?![\w-]))/g, "$1zettel/daemon");
  if (/(^|\/)go\.mod$/.test(path)) return imported.replace(/(^|\s)agent-repld(?=$|\s)/g, "$1zettel/daemon");
  if (/(^|\/)coverage-baseline\.json$/.test(path)) return imported.replace('"agent-repld"', '"zettel/daemon"');
  return imported;
}

export function productLine(line, path, context) {
  return daemonModule(line, path).replace(OLD_NAME, (matched, offset) => {
    const end = offset + matched.length;
    if (matched === "agent-repl") {
      const { token, from, to } = tokenAround(line, offset, end);
      if (from === offset) {
        if (/^agent-repld(?![a-z])/.test(token)) return "zettel\u0000";
        if (token === "agent-repl-zettel-directory") return "\u0001";
        return productHyphenated(token, line, from, to, path, context);
      }
      // A structure's constructor carries the name after `make-`.
      if (token.startsWith("make-agent-repl-") && context.elisp.has(token.slice("make-".length))) return "zettel-workspace";
      return /^d(?![a-z])/.test(line.slice(end)) ? "zettel\u0000" : "zettel";
    }
    if (matched === matched.toUpperCase()) return "ZETTEL";
    if (matched[0] === "A" || matched.includes(" ")) return "Zettel";
    return "zettel";
  })
    // The command's `d` goes with its name; the data directory's setting
    // loses the product's name twice over.
    .replace(/\u0000d/g, "")
    .replace(/\u0000/g, "")
    .replace(/\u0001-zettel-directory/g, "zettel-directory")
    // "an agent-repl workspace" is "a Zettel workspace".
    .replace(/\b([Aa])n (?=[`"']?zettel)/gi, "$1 ");
}

export const PASSES = {
  learn: { protectedPaths: LEARN_PROTECTED_PATHS, line: (line) => learnLine(line), path: (path) => learnPath(path) },
  product: {
    protectedPaths: PRODUCT_PROTECTED_PATHS,
    movesProtected: true,
    prepare: productContext,
    line: productLine,
    path: (path, context) => productLine(path, path, context),
  },
};

// ---- the transform ----------------------------------------------------------

function git(root, args) {
  return execFileSync("git", ["-C", root, ...args], { encoding: "utf8", maxBuffer: 1 << 30 });
}

function trackedFiles(root) {
  return git(root, ["ls-files", "-z"]).split("\0").filter(Boolean);
}

// transformText applies a pass's line rule to a file's text, line by line.
export function transformText(pass, text, path = "", context = undefined) {
  return text.split("\n").map((line) => pass.line(line, path, context)).join("\n");
}

// readLink answers a symbolic link's target, or null for anything else.
function readLink(full) {
  try {
    return lstatSync(full).isSymbolicLink() ? readlinkSync(full) : null;
  } catch (cause) {
    if (cause.code === "ENOENT") return null;
    fail(`reading ${full} failed: ${cause.message}`);
  }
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
  const files = tree.files();
  // readText answers a file's text, or null for what has none: a binary
  // file, a symbolic link, and a tracked path with no file (a submodule, or
  // a file deleted and not yet committed).
  const readText = (path) => {
    const full = join(root, path);
    let bytes;
    try {
      if (lstatSync(full).isSymbolicLink()) return null;
      bytes = readFileSync(full);
    } catch (cause) {
      if (cause.code === "ENOENT" || cause.code === "EISDIR") return null;
      fail(`reading ${path} failed: ${cause.message}`);
    }
    return bytes.includes(0) ? null : bytes.toString("utf8");
  };
  const context = pass.prepare ? pass.prepare(files, readText) : undefined;
  for (const path of files) {
    if (isProtected(pass, path)) {
      // A protected file's text is never rewritten. A pass that renames the
      // directories above it still moves it with them.
      if (pass.movesProtected) {
        const target = pass.path(path, context);
        if (target !== path) moved.push([path, target]);
      }
      continue;
    }
    const full = join(root, path);
    const link = readLink(full);
    if (link !== null) {
      // A symbolic link's text is its target, renamed like any other text.
      const target = pass.line(link, path, context);
      if (target !== link) {
        changed.push(path);
        if (!check) {
          unlinkSync(full);
          symlinkSync(target, full);
        }
      }
    } else {
      const text = readText(path);
      if (text !== null) {
        const renamed = transformText(pass, text, path, context);
        if (renamed !== text) {
          changed.push(path);
          if (!check) writeFileSync(full, renamed);
        }
      }
    }
    const target = pass.path(path, context);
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
